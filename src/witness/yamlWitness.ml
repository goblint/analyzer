(** YAML witness generation and validation. *)

open Analyses
open GoblintCil

let uuid_random_state = Random.State.make_self_init ()

module Entry =
struct
  open YamlWitnessType

  (* yaml_conf is too verbose *)
  (* let yaml_conf: Yaml.value = Json_repr.convert (module Json_repr.Yojson) (module Json_repr.Ezjsonm) (!GobConfig.json_conf) in *)
  let producer: Producer.t = {
    name = "Goblint";
    version = Goblint_build_info.version;
    command_line = Some GobSys.command_line;
  }

  let metadata ~format_version ?task (): Metadata.t =
    let uuid = Uuidm.v4_gen uuid_random_state () in
    let conf_format_version = YamlWitnessVersion.of_option () in
    if not (YamlWitnessVersion.leq format_version conf_format_version) then
      M.warn_noloc ~category:Witness "witness entry version (%a) exceeds configured witness.yaml.format-version (%a)" YamlWitnessVersion.pretty format_version YamlWitnessVersion.pretty conf_format_version;
    let creation_time = TimeUtil.iso8601_now () in
    {
      format_version = YamlWitnessVersion.show format_version;
      uuid = Uuidm.to_string uuid;
      creation_time;
      producer;
      task
    }

  let with_metadata ~task entry_type: Entry.t = {
    entry_type;
    metadata = metadata ~format_version:(EntryType.min_version entry_type) ~task ();
  }

  let task ~input_files ~data_model ~(specification): Task.t =
    {
      input_files;
      input_file_hashes = List.map (fun file ->
          (file, WitnessUtil.sha256_file file)
        ) input_files;
      data_model;
      language = "C";
      specification
    }

  let location ~location:(loc: Cil.location) ~(location_function): Location.t =
    {
      file_name = loc.file;
      line = loc.line;
      column = Some loc.column;
      function_ = Some location_function;
    }

  let location_invariant ~location ~(invariant): InvariantSet.InvariantKind.t =
    Invariant {
      invariant_type = LocationInvariant {
          location;
          value = invariant;
          format = "c_expression";
          labels = None;
        };
    }

  let loop_invariant ~location ~(invariant): InvariantSet.InvariantKind.t =
    Invariant {
      invariant_type = LoopInvariant {
          location;
          value = invariant;
          format = "c_expression";
          labels = None;
        };
    }

  let loop_transition_invariant ~location ~(invariant): InvariantSet.InvariantKind.t =
    Invariant {
      invariant_type = LoopTransitionInvariant {
          location;
          value = invariant;
          format = "ext_c_expression";
          labels = None;
        };
    }

  (* non-standard extension *)
  let flow_insensitive_invariant ~(invariant): InvariantSet.InvariantKind.t =
    Invariant {
      invariant_type = FlowInsensitiveInvariant {
          value = invariant;
          format = "c_expression";
        };
    }

  let invariant_set ~task ~(invariants): Entry.t =
    with_metadata ~task @@ InvariantSet {
      content = invariants;
    }

  let ghost_variable' ~variable ~type_ ~(initial): GhostInstrumentation.Variable.t = {
    name = variable;
    scope = "global";
    type_;
    initial = {
      value = initial;
      format = "c_expression";
    };
  }

  let ghost_update' ~variable ~(expression): GhostInstrumentation.Update.t = {
    variable;
    value = expression;
    format = "c_expression";
  }

  let ghost_location_update' ~location ~(updates): GhostInstrumentation.LocationUpdate.t = {
    location;
    updates;
  }

  let ghost_instrumentation ~task ~variables ~(location_updates): Entry.t =
    with_metadata ~task @@ GhostInstrumentation {
      ghost_variables = variables;
      ghost_updates = location_updates;
    }

  let concurrency_metadata ~task =
    metadata ~format_version:YamlWitnessVersion.v2_1 ~task ()
end

let yaml_entries_to_file yaml_entries file =
  let yaml = `A yaml_entries in
  (* Yaml_unix.to_file_exn file yaml *)
  (* to_file/to_string uses a fixed-size buffer... *)
  let text = match GobYaml.to_string' yaml with
    | Ok text -> text
    | Error (`Msg m) -> failwith ("Yaml.to_string: " ^ m)
  in
  Batteries.output_file ~filename:(Fpath.to_string file) ~text

let entry_type_enabled entry_type =
  List.mem entry_type (GobConfig.get_string_list "witness.yaml.entry-types")

let invariant_type_enabled invariant_type =
  List.mem invariant_type (GobConfig.get_string_list "witness.yaml.invariant-types")

module Concurrency =
struct
  let entry_type = "x_c2rust_concurrency"

  let yaml_int x = `Float (float_of_int x)

  let target () =
    match GobConfig.get_string "exp.architecture" with
    | "64bit" -> "x86_64-linux-gnu"
    | "32bit" -> "i686-linux-gnu"
    | architecture -> architecture

  (* Anchors must refer to the task's own source, never to headers. *)
  let sources: (string, string option) Hashtbl.t = Hashtbl.create 3

  let read_source file =
    match Hashtbl.find_opt sources file with
    | Some source -> source
    | None ->
      let source =
        if List.mem file (GobConfig.get_string_list "files") then
          try Some (BatFile.with_file_in file BatIO.read_all) with Sys_error _ -> None
        else
          None
      in
      Hashtbl.replace sources file source;
      source

  (** Byte offsets of the first character and of the terminating newline (or end) of a one-based line. *)
  let line_bounds source line =
    let rec line_start offset remaining =
      if remaining <= 1 then Some offset
      else
        match String.index_from_opt source offset '\n' with
        | Some newline -> line_start (newline + 1) (remaining - 1)
        | None -> None
    in
    if line < 1 then None
    else
      Option.bind (line_start 0 line) (fun first ->
          if first > String.length source then None
          else Some (first, Option.value (String.index_from_opt source first '\n') ~default:(String.length source))
        )

  let anchor offset text = `O [("offset", yaml_int offset); ("text", `String text)]

  let is_space c = c = ' ' || c = '\t' || c = '\r'

  let rec trim_right source first last =
    if last > first && is_space source.[last - 1] then trim_right source first (last - 1) else last

  let source_anchor_location loc =
    match read_source loc.file with
    | None -> None
    | Some source ->
      match line_bounds source loc.line with
      | None -> None
      | Some (first, last) ->
        let rec skip_space i = if i < last && is_space source.[i] then skip_space (i + 1) else i in
        let first = skip_space first in
        let last = trim_right source first last in
        if first = last then None
        else Some (anchor first (String.sub source first (last - first)))

  let source_anchor (v: varinfo) = source_anchor_location v.vdecl

  let is_ascii source first last =
    let rec go i = i >= last || (Char.code source.[i] < 128 && go (i + 1)) in
    go first

  (** Columns of all CIL statements and instructions per source line. *)
  let line_columns: (string * int, int list) Hashtbl.t Lazy.t = lazy (
    let table = Hashtbl.create 113 in
    let add (loc: location) =
      if loc.line > 0 then
        Hashtbl.replace table (loc.file, loc.line) (loc.column :: Option.value (Hashtbl.find_opt table (loc.file, loc.line)) ~default:[])
    in
    let visitor = object
      inherit Cil.nopCilVisitor
      method! vstmt s = add (CilLocation.get_stmtLoc s).loc; DoChildren (* statement, not expression, locations: as in location_location *)
      method! vinst i = add (Cil.get_instrLoc i); SkipChildren
    end
    in
    Cil.iterGlobals !Cilfacade.current_file (function
        | GFun (fd, loc) -> add loc; ignore (Cil.visitCilFunction visitor fd)
        | _ -> ()
      );
    table
  )

  (** Column of the first token of a line of the task's source.
      Lines with non-ASCII prefixes have none, because byte and character columns could disagree there. *)
  let line_start_column file line =
    match read_source file with
    | None -> None
    | Some source ->
      Option.bind (line_bounds source line) (fun (first, last) ->
          let rec skip_space i = if i < last && is_space source.[i] then skip_space (i + 1) else i in
          let start = skip_space first in
          if start < last && is_ascii source first start then Some (start - first + 1) else None
        )

  (** Whether the first token of a line of the task's source closes a block. No statement begins there, even if CIL
      locates the implicit return of a function there. *)
  let line_starts_with_brace file line =
    match read_source file, line_start_column file line with
    | Some source, Some column ->
      Option.fold ~none:false ~some:(fun (first, _) -> source.[first + column - 1] = '}') (line_bounds source line)
    | _ -> false

  (** Whether a standard location can be exported as a point at which facts hold: the boundary of the statement
      beginning there. The preprocessor keeps the first token of each line in its original column, but tokens
      after a macro expansion are shifted, so CIL columns of later statements on the line need not be original
      columns. Hence only a location at the first token of its line is accepted, and only if all CIL statements
      on that line share its column: then it denotes the boundary before that line's statement. *)
  let is_point_location (loc: location) =
    let columns = Option.value (Hashtbl.find_opt (Lazy.force line_columns) (loc.file, loc.line)) ~default:[] in
    line_start_column loc.file loc.line = Some loc.column && List.for_all (Int.equal loc.column) columns

  let is_ident_char = function
    | 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' -> true
    | _ -> false

  (** Exact anchor of the unique call [fname(...)] between the location's start and end lines. *)
  let call_anchor (loc: location) fname =
    match read_source loc.file with
    | None -> None
    | Some source ->
      let last_line = if loc.endLine >= loc.line then loc.endLine else loc.line in
      match line_bounds source loc.line, line_bounds source last_line with
      | Some (first, _), Some (_, last) ->
        let n = String.length fname in
        let rec skip_space i = if i < last && (is_space source.[i] || source.[i] = '\n') then skip_space (i + 1) else i in
        let rec candidates i acc =
          if i + n > last then List.rev acc
          else
            let acc =
              if String.sub source i n = fname
              && (i = 0 || not (is_ident_char source.[i - 1]))
              && (let j = skip_space (i + n) in j < last && source.[j] = '(') then
                i :: acc
              else
                acc
            in
            candidates (i + 1) acc
        in
        (* Find the parenthesis closing the one at [i], skipping string and character literals. *)
        let rec close i depth =
          if i >= String.length source then None
          else
            match source.[i] with
            | '(' -> close (i + 1) (depth + 1)
            | ')' when depth = 1 -> Some i
            | ')' -> close (i + 1) (depth - 1)
            | ('"' | '\'') as quote -> literal (i + 1) quote depth
            | _ -> close (i + 1) depth
        and literal i quote depth =
          if i >= String.length source then None
          else if source.[i] = '\\' then literal (i + 2) quote depth
          else if source.[i] = quote then close (i + 1) depth
          else literal (i + 1) quote depth
        in
        begin match candidates first [] with
          | [start] ->
            Option.map (fun stop ->
                anchor start (String.sub source start (stop + 1 - start))
              ) (close (skip_space (start + n)) 0)
          | _ -> None
        end
      | _ -> None

  (** An allocation object: the generations of an allocation site, which Goblint's heap variables of its node
      represent. The exporter registers one of them, by vid, for each allocation it exports, and maps the others to it.
      Its type is that of the accesses to it, as heap variables have none, and its size that of the allocation, if
      known. *)
  type allocation = {
    var: varinfo; (** The heap variable that represents all of them. *)
    name: string;
    site: Yaml.value; (** Anchor of the allocating call. *)
    many: bool; (** Whether the site may allocate more than one generation. *)
    bytes: int option;
    typ: typ;
  }

  let allocations: (int, allocation) Hashtbl.t = Hashtbl.create 17

  let allocation (v: varinfo) = Hashtbl.find_opt allocations v.vid

  (** The type of a global, or of an allocation. *)
  let object_type (v: varinfo) = match allocation v with Some a -> a.typ | None -> v.vtype

  let object_name (v: varinfo) = match allocation v with Some a -> a.name | None -> v.vname

  let object_site (v: varinfo) = match allocation v with Some a -> Some a.site | None -> source_anchor v

  let object_bytes (v: varinfo) =
    match allocation v with
    | Some {bytes = Some bytes; _} -> `Float (float_of_int bytes)
    | Some {bytes = None; _} -> `Null
    | None ->
      try `Float (float_of_int (Cilfacade.bytesSizeOf v.vtype))
      with Cil.SizeOfError _ -> `Null

  let id prefix (v: varinfo) = prefix ^ object_name v

  (** The kind of a lock is its discipline: an rwlock can be held for reading, all other locks only exclusively, which
      makes them mutexes. *)
  let lock_kind (t: typ) =
    let typ = CilType.Typ.show t in
    if BatString.exists typ "rwlock" then Some "rwlock"
    else if BatString.exists typ "mutex" || BatString.exists typ "spinlock" then Some "mutex"
    else None

  (** Synchronization objects are not data regions: their library operations are neither plain nor atomic accesses. *)
  let rec is_sync_type = function
    | TNamed ({tname = "pthread_mutex_t" | "pthread_rwlock_t" | "pthread_cond_t" | "pthread_barrier_t" | "pthread_spinlock_t" | "pthread_once_t" | "sem_t"; _}, _) -> true
    | TNamed ({ttype; _}, _) -> is_sync_type ttype
    | TArray (t, _, _) -> is_sync_type t
    | _ -> false

  let is_sync_object (v: varinfo) = is_sync_type v.vtype

  let rec contains_sync_type t =
    is_sync_type t || match unrollType t with
    | TArray (t, _, _) -> contains_sync_type t
    | TComp (ci, _) -> List.exists (fun f -> contains_sync_type f.ftype) ci.cfields
    | _ -> false

  (** The type at an offset, if the offset is well-typed. *)
  let rec offset_type t (offset: offset) =
    match unrollType t, offset with
    | _, NoOffset -> Some t
    | TArray (t, _, _), Index (_, offset) -> offset_type t offset
    | TComp (ci, _), Field (f, offset) when CilType.Compinfo.equal f.fcomp ci -> offset_type f.ftype offset
    | _ -> None

  (** The index of a per-element lock in the offset of a must-held lock: the element that an access touches, i.e., the
      lock is in the same element of an array as the accessed part. Goblint's must-held locks have no negative
      indices. *)
  let each_index = Z.minus_one

  let is_each_index e = match getInteger e with Some i -> Z.equal i each_index | None -> false

  (** The offset in an object of the first element's part, for a per-element lock or a region of every element. *)
  let rec first_element: offset -> offset = function
    | NoOffset -> NoOffset
    | Field (f, offset) -> Field (f, first_element offset)
    | Index (e, offset) -> Index ((if is_each_index e then zero else e), first_element offset)

  (** The offset of an access or lock relative to its object. An offset of fields in an array of structs, e.g., in an
      allocation accessed through a pointer to its start, is in the first element. *)
  let normalize_offset (v: varinfo) offset =
    let t = object_type v in
    match unrollType t, offset with
    | TArray (elem, _, _), Field _ when offset_type t offset = None && offset_type elem offset <> None -> Index (zero, offset)
    | _ -> offset

  (** The offset and length in bytes of the non-empty part of a variable at a well-typed constant offset. An array of
      unknown length, e.g., an allocation of unknown size, has no end. *)
  let byte_range (v: varinfo) offset =
    let t = object_type v in
    let offset = first_element offset in
    match offset_type t offset with
    | None -> None
    | Some _ ->
      let size () = match unrollType t with TArray (_, None, _) -> max_int | _ -> bitsSizeOf t in
      match bitsOffset t offset, size () with
      | (start, width), size when start >= 0 && width > 0 && start + width <= size && start mod 8 = 0 && width mod 8 = 0 ->
        Some (start / 8, width / 8)
      | _ -> None
      | exception SizeOfError _ -> None

  (** The stride and count in bytes of the array whose every element an offset selects: of the array at the first
      index for which [each] holds. *)
  let rec strided ~each t (offset: offset) =
    match unrollType t, offset with
    | TArray (elem, length, _), Index (e, _) when each e ->
      let count = Option.bind length (fun l -> Option.bind (getInteger (constFold true l)) (fun z -> if Z.fits_int z then Some (Z.to_int z) else None)) in
      (try Some (Cilfacade.bytesSizeOf elem, count) with SizeOfError _ -> None)
    | TArray (elem, _, _), Index (_, offset) -> strided ~each elem offset
    | TComp (ci, _), Field (f, offset) when CilType.Compinfo.equal f.fcomp ci -> strided ~each f.ftype offset
    | _ -> None

  let yaml_count = function Some count -> `Float (float_of_int count) | None -> `Null

  (** A region of a global object: the part selected by a path of nested struct fields, possibly in every element of an
      array of structs, or the whole object if the path is empty. *)
  module Region =
  struct
    (** A step of a path: a struct member, or every element of an array, i.e., the same part of each of its elements. A
        path has at most one [Each], followed by a member. *)
    type step = Member of fieldinfo | Each

    type t = varinfo * step list

    let equal_step a b = match a, b with
      | Member f, Member f' -> CilType.Fieldinfo.equal f f'
      | Each, Each -> true
      | _ -> false

    let component = function Member f -> f.fname | Each -> "-" (* not a C identifier *)

    let name ((v, path): t) = String.concat "." (object_name v :: List.map component path)
    let offset path = List.fold_right (fun step offset -> match step with
        | Member f -> Field (f, offset)
        | Each -> Index (integer (Z.to_int each_index), offset)
      ) path NoOffset

    let rec is_prefix path path' =
      match path, path' with
      | [], _ -> true
      | s :: path, s' :: path' -> equal_step s s' && is_prefix path path'
      | _ :: _, [] -> false

    (** The stride and count of a region of every element of an array. *)
    let strided ((v, path): t) = strided ~each:is_each_index (object_type v) (offset path)

    (** The smallest region containing an accessed offset. An element of an array of structs is in the region of every
        element, at most one level deep. Other array elements and union members are not distinguished from the whole
        array or union. An offset that does not fit the type may access anything in the object. *)
    let accessed_fields (v: varinfo) offset =
      let is_struct t = match unrollType t with TComp ({cstruct = true; _}, _) -> true | _ -> false in
      let rec path ~each t (offset: offset) =
        match unrollType t, offset with
        | _, NoOffset -> []
        | TComp (ci, _), Field (f, offset) when ci.cstruct -> Member f :: path ~each f.ftype offset
        | TArray (elem, _, _), Index (_, (Field _ as offset)) when each && is_struct elem -> Each :: path ~each:false elem offset
        | _ -> []
      in
      let t = object_type v in
      let offset = normalize_offset v offset in
      match offset_type t (first_element offset) with
      | Some _ -> path ~each:true t offset
      | None -> []
  end

  (** A lock at a constant offset in a global object, or a per-element lock, whose offset has [each_index] as the index
      of the element that an access touches. *)
  module Lock =
  struct
    type t = {var: varinfo; offset: offset; bytes: int; (** Offset in bytes, in the first element for a per-element lock. *) kind: string}

    let name lock =
      let rec components: offset -> string list = function
        | NoOffset -> []
        | Field (f, offset) -> f.fname :: components offset
        | Index (e, offset) when is_each_index e -> Region.component Each :: components offset
        | Index (e, offset) -> (match getInteger e with Some i -> Z.to_string i | None -> assert false (* constant *)) :: components offset
      in
      String.concat "." (object_name lock.var :: components lock.offset)

    (** The stride and count of a per-element lock. *)
    let strided lock = strided ~each:is_each_index (object_type lock.var) lock.offset

    let rec eaches: offset -> int = function
      | NoOffset -> 0
      | Field (_, offset) -> eaches offset
      | Index (e, offset) -> (if is_each_index e then 1 else 0) + eaches offset

    let is_per_element lock = eaches lock.offset > 0

    (** A must-held lock is in a global, or in an allocation. In an allocation of many generations, it is the lock in
        the generation of the access, i.e., a per-instance lock. A per-element lock is in the element of an array that
        the access touches, at most one level deep. *)
    let of_must_lock ((var, offset): LockDomain.MustLock.t) =
      let t = object_type var in
      match normalize_offset var (Offset.Z.to_cil offset) with
      | NoOffset -> Option.map (fun kind -> {var; offset = NoOffset; bytes = 0; kind}) (lock_kind t)
      | offset ->
        match Option.bind (offset_type t (first_element offset)) lock_kind, byte_range var offset with
        | Some kind, Some (bytes, _) ->
          let lock = {var; offset; bytes; kind} in
          if eaches offset > 1 || (is_per_element lock && strided lock = None) then None else Some lock
        | _ -> None

    (** Whether the lock is a part of the region. *)
    let is_in ((v, path): Region.t) lock =
      CilType.Varinfo.equal v lock.var && Region.is_prefix path (Region.accessed_fields v lock.offset)

    (** Whether a per-element lock can protect a region: one of every element of the same array in the same object. A
        lock of a single instance can protect any region. *)
    let can_protect ((v, path): Region.t) lock =
      if not (is_per_element lock) then true
      else
        let rec before_each: offset -> offset option = function
          | NoOffset -> None
          | Field (f, offset) -> Option.map (fun o -> Field (f, o)) (before_each offset)
          | Index (e, _) when is_each_index e -> Some NoOffset
          | Index (e, offset) -> Option.map (fun o -> Index (e, o)) (before_each offset)
        in
        let rec path_before_each = function
          | [] -> None
          | Region.Each :: _ -> Some []
          | s :: path -> Option.map (fun p -> s :: p) (path_before_each path)
        in
        CilType.Varinfo.equal v lock.var &&
        match before_each lock.offset, path_before_each path with
        | Some lock_prefix, Some region_prefix -> CilType.Offset.equal lock_prefix (Region.offset region_prefix)
        | _ -> false
  end

  let globals () =
    List.filter_map (function
        | GVar (v, _, _) when not (Cil.isFunctionType v.vtype) -> Some v
        | _ -> None
      ) !Cilfacade.current_file.globals

  (** The globals and the registered allocations. *)
  let objects () =
    globals () @ List.sort CilType.Varinfo.compare (Hashtbl.fold (fun _ a acc -> a.var :: acc) allocations [])

  (** Library functions without a special that neither keep nor return pointers from their arguments. *)
  let non_capturing = [
    "printf"; "fprintf"; "dprintf"; "sprintf"; "snprintf"; "vprintf"; "vfprintf"; "vsprintf"; "vsnprintf";
    "puts"; "fputs"; "fputc"; "putc"; "fwrite"; "fread"; "scanf"; "fscanf"; "sscanf";
    "read"; "write"; "pread"; "pwrite"; "recv"; "recvfrom"; "send"; "sendto";
    "memcmp"; "bcmp"; "strcasecmp"; "strncasecmp"; "strspn"; "strcspn"; "strnlen"; "strdup"; "strndup";
    "atoi"; "atol"; "atoll"; "atof"; "time"; "gettimeofday"; "clock_gettime"; "nanosleep";
    "stat"; "fstat"; "lstat"; "open"; "fopen";
    "sigemptyset"; "sigfillset"; "sigaddset"; "sigdelset"; "sigprocmask"; "pthread_sigmask"; "sigaction";
    "select"; "poll"; "pipe";
    "pthread_mutex_destroy"; "pthread_mutexattr_init"; "pthread_mutexattr_destroy";
    "pthread_cond_init"; "pthread_cond_destroy"; "pthread_condattr_init"; "pthread_condattr_destroy";
    "pthread_rwlock_init"; "pthread_rwlock_destroy"; "pthread_rwlockattr_init"; "pthread_rwlockattr_destroy";
    "pthread_spin_init"; "pthread_spin_destroy"; "pthread_barrier_destroy";
    "pthread_attr_init"; "pthread_attr_destroy"; "pthread_attr_setstacksize"; "pthread_attr_setdetachstate";
  ]

  (** The name of a library function without the prefixes and suffixes of its builtin and fortified variants. *)
  let library_name name =
    let chop_prefix p s = if String.starts_with ~prefix:p s then String.sub s (String.length p) (String.length s - String.length p) else s in
    let chop_suffix p s = if String.ends_with ~suffix:p s then String.sub s 0 (String.length s - String.length p) else s in
    let name = chop_prefix "__builtin_" name in
    if String.ends_with ~suffix:"_chk" name then chop_prefix "__" (chop_suffix "_chk" name) else name

  (** The addresses of globals, as the global and the accessed fields, that may escape: only these can be the target
      of an unknown pointer. A pointer derived from the address of a global is contained if it only flows
      - into local variables and parameters of pointer type whose address is not taken, by assignments, by calls of
        the file's functions and by thread creations,
      - and from them only into dereferences, comparisons, and arguments of library functions that neither keep it
        nor return it, unless their result is contained, too.

      Such pointers only exist in variables whose values Goblint tracks, so it attributes all accesses through them to
      the global. Any other use lets the address escape, e.g., storing it in memory or a global, returning it, casting
      it to an integer, passing it to unknown code or a function pointer, or as a variadic argument of the file's
      functions. Since Goblint does not track casts to or from pointers to floats, the address of a float always
      escapes, and so does every address cast to a pointer to a float. *)
  let escaping_addresses (file: file): Region.t list =
    let fundecs = Hashtbl.create 113 in
    List.iter (function GFun (fd, _) -> Hashtbl.replace fundecs fd.svar.vid fd | _ -> ()) file.globals;
    let global_escapes = ref [] in
    let global_flows = Hashtbl.create 17 in (* the addresses of globals that flow into a local, by its vid *)
    let local_escapes = Hashtbl.create 113 in
    let local_flows = Hashtbl.create 113 in (* the locals that flow into a local, by vid *)
    let candidate (x: varinfo) = not x.vglob && Cil.isPointerType x.vtype in
    let is_float t = match Cil.unrollType t with TFloat _ -> true | _ -> false in
    let escape = List.iter (function
        | `Global g -> global_escapes := g :: !global_escapes
        | `Local (x: varinfo) -> Hashtbl.replace local_escapes x.vid ()
      )
    in
    let flow sources (x: varinfo) =
      if candidate x then
        List.iter (function
            | `Global g -> Hashtbl.add global_flows x.vid g
            | `Local (y: varinfo) -> Hashtbl.add local_flows x.vid y.vid
          ) sources
      else
        escape sources
    in
    (* The addresses and locals that the value of an expression may be derived from. *)
    let rec value = function
      | Const _ | SizeOf _ | SizeOfE _ | SizeOfStr _ | AlignOf _ | AlignOfE _ | AddrOfLabel _ -> []
      | Lval (Var x, NoOffset) when candidate x -> [`Local x]
      | Lval lv -> access lv; []
      | AddrOf lv | StartOf lv -> address lv
      | Real e | Imag e | UnOp (_, e, _) -> ignore (value e); [] (* numbers, or the negation of a pointer *)
      | BinOp ((PlusPI | IndexPI | MinusPI), p, i, _) -> ignore (value i); value p
      | BinOp (_, a, b, _) -> ignore (value a); ignore (value b); [] (* comparisons and differences of pointers *)
      | Question (c, a, b, _) -> ignore (value c); value a @ value b
      | CastE (_, t, e) ->
        let sources = value e in
        begin match Cil.unrollType t with
          | TPtr (pointee, _) when not (is_float pointee) -> sources
          | _ -> escape sources; [] (* Goblint also turns addresses cast to pointers to floats into unknown pointers *)
        end
    and address = function
      | Var v, offset when v.vglob ->
        offsets offset;
        if Cil.isFunctionType v.vtype then []
        else if is_float v.vtype then (escape [`Global (v, offset)]; []) (* Goblint loses it when cast to another type *)
        else [`Global (v, offset)]
      | Var x, offset -> offsets offset; escape [`Local x]; [] (* the local's value is no longer tracked *)
      | Mem e, offset -> offsets offset; value e
    and access = function
      | Var _, offset -> offsets offset
      | Mem e, offset -> ignore (value e); offsets offset
    and offsets = function
      | NoOffset -> ()
      | Field (_, offset) -> offsets offset
      | Index (e, offset) -> ignore (value e); offsets offset
    in
    let assign lv sources =
      match lv with
      | Var x, NoOffset -> flow sources x
      | _ -> access lv; escape sources
    in
    let call ret fexp args =
      let result sources = Option.iter (fun lv -> assign lv sources) ret in
      let contained () = List.iter (fun a -> ignore (value a)) args in
      let escaping () = List.iter (fun a -> escape (value a)) args; result [] in
      match fexp with
      | Lval (Var f, NoOffset) when Hashtbl.mem fundecs f.vid ->
        let rec pass formals args =
          match formals, args with
          | x :: formals, a :: args -> flow (value a) x; pass formals args
          | [], args -> List.iter (fun a -> escape (value a)) args (* variadic *)
          | _, [] -> ()
        in
        pass (Hashtbl.find fundecs f.vid).sformals args;
        result [] (* the callee's results escape at its return *)
      | Lval (Var f, NoOffset) when Cil.isFunctionType f.vtype ->
        let open LibraryDesc in
        begin match (LibraryFunctions.find ~nowarn:true f).special args with
          | ThreadCreate {start_routine; arg; _} ->
            contained ();
            begin match Cil.stripCasts start_routine with
              | AddrOf (Var s, NoOffset) | Lval (Var s, NoOffset) when Hashtbl.mem fundecs s.vid ->
                begin match (Hashtbl.find fundecs s.vid).sformals with
                  | x :: _ -> flow (value arg) x
                  | [] -> ()
                end
              | _ -> escape (value arg)
            end;
            result []
          | Memcpy {dest; _} | Memset {dest; _} | Strcpy {dest; _} | Strcat {dest; _} -> contained (); result (value dest)
          | Strstr {haystack; _} -> contained (); result (value haystack)
          | Identity e -> contained (); result (value e)
          | Realloc {ptr; _} -> contained (); result (value ptr)
          | Unknown when library_name f.vname = "fgets" -> contained (); result (match args with s :: _ -> value s | [] -> [])
          | Unknown when List.mem (library_name f.vname) non_capturing -> contained (); result []
          | Unknown | ThreadExit _ | Globalize _ -> escaping ()
          | Malloc _ | Calloc _ | Alloca _ | Free _ | Bzero _ | Strlen _ | Strcmp _ | Math _ | Assert _ | Bounded _
          | Lock _ | Unlock _ | ThreadJoin _ | ThreadSelf | Signal _ | Broadcast _ | MutexAttrSetType _ | MutexInit _
          | SemInit _ | SemWait _ | SemPost _ | SemDestroy _ | Wait _ | TimedWait _ | BarrierWait _ | BarrierInit _
          | Setjmp _ | Longjmp _ | Once _ | Abort | Rand ->
            contained (); result []
          | exception _ -> escaping ()
        end
      | _ -> ignore (value fexp); escaping ()
    in
    let rec init = function
      | SingleInit e -> escape (value e)
      | CompoundInit (_, inits) -> List.iter (fun (_, i) -> init i) inits
    in
    let visitor = object
      inherit Cil.nopCilVisitor
      method! vinst = function
        | Set (lv, e, _, _) -> assign lv (value e); SkipChildren
        | Call (ret, fexp, args, _, _) -> call ret fexp args; SkipChildren
        | VarDecl _ -> SkipChildren
      method! vstmt s =
        begin match s.skind with
          | Return (Some e, _, _) -> escape (value e)
          | If (e, _, _, _, _) | Switch (e, _, _, _, _) | ComputedGoto (e, _) -> ignore (value e)
          | Asm {outputs; inputs; _} ->
            List.iter (fun (_, _, lv) -> access lv) outputs;
            List.iter (fun (_, _, e) -> escape (value e)) inputs
          | _ -> ()
        end;
        DoChildren
    end
    in
    List.iter (function
        | GFun (fd, _) -> ignore (Cil.visitCilBlock visitor fd.sbody)
        | GVar (_, {init = Some i}, _) -> init i
        | _ -> ()
      ) file.globals;
    (* A local escapes if something it flows into escapes. *)
    let worklist = Queue.create () in
    Hashtbl.iter (fun x () -> Queue.add x worklist) local_escapes;
    while not (Queue.is_empty worklist) do
      let x = Queue.pop worklist in
      global_escapes := Hashtbl.find_all global_flows x @ !global_escapes;
      List.iter (fun y ->
          if not (Hashtbl.mem local_escapes y) then (
            Hashtbl.replace local_escapes y ();
            Queue.add y worklist
          )
        ) (Hashtbl.find_all local_flows x)
    done;
    List.map (fun ((v: varinfo), offset) -> (v, Region.accessed_fields v offset)) !global_escapes

  (** Whether a CFG edge may access a global, or memory through an unknown pointer if [None]. It can only do so by naming
      the global or by dereferencing a pointer. A call of a library function only accesses memory reachable from its
      arguments, i.e., an argument must name the global or read a value, which may be a pointer. *)
  let edge_may_access (target: varinfo option) (edge: Edge.t) =
    let named v = match target with Some g -> CilType.Varinfo.equal g v | None -> false in
    (* Whether evaluating an expression may access the target, and whether it reads any value. *)
    let rec exp ~reads = function
      | Const _ | SizeOf _ | SizeOfE _ | SizeOfStr _ | AlignOf _ | AlignOfE _ | AddrOfLabel _ -> false
      | Lval lv -> reads || lval lv
      | AddrOf lv | StartOf lv -> address ~reads lv
      | UnOp (_, e, _) | CastE (_, _, e) | Real e | Imag e -> exp ~reads e
      | BinOp (_, a, b, _) -> exp ~reads a || exp ~reads b
      | Question (c, a, b, _) -> exp ~reads c || exp ~reads a || exp ~reads b
    and lval (host, off) = (match host with Var v -> named v | Mem _ -> true) || offset off
    and address ~reads (host, off) = (match host with Var v -> reads && named v | Mem e -> exp ~reads e) || offset off
    and offset = function
      | NoOffset -> false
      | Field (_, off) -> offset off
      | Index (e, off) -> exp ~reads:false e || offset off
    in
    match edge with
    | Assign (lv, e) -> lval lv || exp ~reads:false e
    | Proc (ret, Lval (Var _, NoOffset), args) ->
      Option.fold ~none:false ~some:lval ret || List.exists (exp ~reads:true) args
    | Proc _ | ASM _ | VDecl _ -> true
    | Test (e, _) | Ret (Some e, _) -> exp ~reads:false e
    | Ret (None, _) | Entry _ | Skip -> false

  (** The exportable locks among must-held ones that can protect a region, with the must-held lock each one is. A
      per-instance lock can only protect a region of its own object. *)
  let exportable_locks ((global, _) as region: Region.t) (locks: LockDomain.MustLock.t list) =
    List.filter_map (fun must_lock ->
        match Lock.of_must_lock must_lock with
        | Some lock when object_site lock.var <> None && not (Lock.is_in region lock) (* a lock cannot protect itself *)
                         && (match allocation lock.var with Some {many = true; _} -> CilType.Varinfo.equal lock.var global | _ -> true)
                         && Lock.can_protect region lock ->
          Some (must_lock, lock)
        | _ -> None
      ) locks

  (** The exportable locks of a must-lockset that can protect a region. *)
  let region_locks region locks =
    if LockDomain.MustLockset.is_all locks then [] (* never accessed *)
    else List.map snd (exportable_locks region (LockDomain.MustLockset.elements locks))

  (** The facts that [protect] finds for the largest regions of a global, top-down from the whole object. Each access
      consists of the accessed path and some data. [protect region accesses] gives the facts for a data region with
      the accesses that may reach it, and whether no part of it needs to be considered. The parts of a struct are its
      members, and those of an array of structs the members of every element, at most one level deep. A part with a
      synchronization object is not a data region, and a bit-field shares its memory location with others. *)
  let fold_regions (global: varinfo) accesses protect =
    let is_struct t = match unrollType t with TComp ({cstruct = true; _}, _) -> true | _ -> false in
    let rec regions path t accesses =
      let region = (global, List.rev path) in
      let is_data = match path with
        | [] -> not (contains_sync_type t) && (byte_range global NoOffset <> None || (match unrollType t with TArray (_, None, _) -> true | _ -> false))
        | Region.Member {fbitfield = None; _} :: _ -> not (contains_sync_type t) && byte_range global (Region.offset (List.rev path)) <> None
        | _ -> false
      in
      let (facts, done_) = if is_data then protect region accesses else ([], false) in
      (* The regions of a part, with the accesses that may reach it: those of the whole, or of the part. *)
      let part steps t =
        let rec reaching steps accessed =
          match steps, accessed with
          | [], _ -> Some accessed
          | _, [] -> Some []
          | s :: steps, s' :: accessed -> if Region.equal_step s s' then reaching steps accessed else None
        in
        regions (List.rev_append steps path) t (List.filter_map (fun (accessed, data) -> Option.map (fun a -> (a, data)) (reaching steps accessed)) accesses)
      in
      if done_ then facts
      else match unrollType t with
        | TComp ({cstruct = true; cfields; _}, _) -> facts @ List.concat_map (fun f -> part [Member f] f.ftype) cfields
        | TArray (elem, _, _) when is_struct elem && not (List.exists (Region.equal_step Each) path) ->
          begin match unrollType elem with
            | TComp ({cfields; _}, _) -> facts @ List.concat_map (fun f -> part [Each; Member f] f.ftype) cfields
            | _ -> facts
          end
        | _ -> facts
    in
    if object_site global = None then [] else regions [] (object_type global) accesses

  (** The largest regions of a global, the whole object or parts of a struct, that are protected by common locks at
      all given accesses to them, with these locks. Each access consists of the accessed fields and the locks held. *)
  let protected_fields (global: varinfo) accesses =
    fold_regions global accesses (fun region accesses ->
        let locks = region_locks region (List.fold_left (fun acc (_, locks) ->
            LockDomain.MustLockset.join acc locks (* join of must set is intersection *)
          ) (LockDomain.MustLockset.all ()) accesses)
        in
        (List.map (fun lock -> (region, lock)) locks, locks <> [])
      )

  (** [epochs] are the epochs besides [whole], and [protected] the protected regions with the epochs that scope them. *)
  let entry ~task ~threads ~points ~accesses ~thread_facts ~epochs ~protected =
    let accesses = List.filter (fun (global, _, _) -> object_site global <> None) accesses in
    let regions = Hashtbl.create 17 in (* by name *)
    let region_vars = Hashtbl.create 17 in
    let locks = Hashtbl.create 17 in (* by name *)
    let lock_vars = Hashtbl.create 17 in
    let add_region ((global, _) as region: Region.t) =
      Hashtbl.replace regions (Region.name region) region;
      Hashtbl.replace region_vars global.vid global
    in
    List.iter (fun ((region, (lock: Lock.t)), _) ->
        add_region region;
        Hashtbl.replace locks (Lock.name lock) lock;
        Hashtbl.replace lock_vars lock.var.vid lock.var
      ) protected;
    List.iter (fun (global, _, _) -> add_region (global, [])) accesses;
    (* An object has only one selector, even if it contains both regions and locks. *)
    let lock_object (v: varinfo) = if Hashtbl.mem region_vars v.vid then id "object_" v else id "lock_object_" v in
    let object_fields =
      let field id (v: varinfo) =
        let kind, instances = match allocation v with
          | Some a -> "allocation", if a.many then "many" else "one"
          | None -> "global", "one"
        in
        (id, `O [
            ("kind", `String kind); ("name", `String (object_name v));
            ("site", Option.get (object_site v)); ("instances", `String instances);
            ("bytes", object_bytes v);
          ])
      in
      Hashtbl.fold (fun _ global objects -> field (id "object_" global) global :: objects) region_vars []
      @ Hashtbl.fold (fun vid lock objects ->
          if Hashtbl.mem region_vars vid then objects else field (lock_object lock) lock :: objects
        ) lock_vars []
    in
    let strided = function
      | Some (stride, count) -> [("stride", yaml_int stride); ("count", yaml_count count)]
      | None -> []
    in
    let region_fields =
      Hashtbl.fold (fun name ((global, path) as region: Region.t) regions ->
          let offset, length = match path with
            | [] -> 0, `Null
            | _ ->
              let (offset, length) = Option.get (byte_range global (Region.offset path)) in
              offset, yaml_int length
          in
          ("region_" ^ name, `O ([
               ("object", `String (id "object_" global));
               ("offset", yaml_int offset); ("length", length);
             ] @ strided (Region.strided region))) :: regions
        ) regions []
    in
    let lock_fields =
      Hashtbl.fold (fun name (lock: Lock.t) locks ->
          let offset = match lock.offset with
            | NoOffset -> []
            | _ -> [("offset", yaml_int lock.bytes)]
          in
          let stride = if Lock.is_per_element lock then strided (Lock.strided lock) else [] in
          ("lock_" ^ name, `O ([("object", `String (lock_object lock.var))] @ offset @ stride @ [("kind", `String lock.kind)])) :: locks
        ) locks []
    in
    let facts =
      List.mapi (fun i ((region, lock), during) ->
          `O [
            ("id", `String (Printf.sprintf "protects_%d" (i + 1)));
            ("predicate", `String "protects"); ("during", `String during);
            ("lock", `String ("lock_" ^ Lock.name lock));
            ("region", `String ("region_" ^ Region.name region));
          ]
        ) protected
      @ List.mapi (fun i (global, thread, kinds) ->
          `O [
            ("id", `String (Printf.sprintf "accesses_%d" (i + 1)));
            ("predicate", `String "accesses"); ("during", `String "whole");
            ("thread", `String thread); ("region", `String (id "region_" global));
            ("kinds", `A (List.map (fun kind -> `String kind) kinds));
          ]
        ) accesses
      @ thread_facts
    in
    let main_entry = Option.value (List.nth_opt (GobConfig.get_string_list "mainfun") 0) ~default:"main" in
    let metadata = Entry.concurrency_metadata ~task in
    let sorted = List.sort (fun (a, _) (b, _) -> String.compare a b) in
    `O [
      ("entry_type", `String entry_type);
      ("metadata", YamlWitnessType.Metadata.to_yaml metadata);
      ("content", `O [
          ("extension_version", `String "0.3");
          ("compilation", `O [
              ("target", `String (target ()));
              ("flags", `A (List.map (fun flag -> `String flag) (GobConfig.get_string_list "pre.cppflags")));
            ]);
          ("threads", `O (("main", `O [("kind", `String "main"); ("entry", `String main_entry)]) :: threads));
          ("points", `O points); ("objects", `O (sorted object_fields)); ("regions", `O (sorted region_fields));
          ("locks", `O (sorted lock_fields)); ("epochs", `O (("whole", `O [("kind", `String "whole")]) :: epochs));
          ("facts", `A facts);
        ]);
    ]
end

module Make (R: ResultQuery.SpecSysSol2) =
struct
  open R
  open SpecSys

  module NH = BatHashtbl.Make (Node)
  module WitnessInvariant = WitnessUtil.YamlInvariant (FileCfg)

  (* TODO: fix location hack *)
  module LH = BatHashtbl.Make (CilType.Location)
  let location_nodes: Node.t list LH.t Lazy.t = lazy (
    let lh = LH.create 113 in
    NH.iter (fun n _ ->
        Option.iter (fun loc ->
            LH.modify_def [] loc (List.cons n) lh
          ) (WitnessInvariant.location_location n)
      ) (Lazy.force nh);
    lh
  )
  let loop_nodes: Node.t list LH.t Lazy.t = lazy (
    let lh = LH.create 113 in
    NH.iter (fun n _ ->
        Option.iter (fun loc ->
            LH.modify_def [] loc (List.cons n) lh
          ) (WitnessInvariant.loop_location n)
      ) (Lazy.force nh);
    lh
  )

  let sanitize_id s =
    String.map (function
        | ('a'..'z' | 'A'..'Z' | '0'..'9' | '_') as c -> c
        | _ -> '_'
      ) s

  module TH = Hashtbl.Make (ThreadIdDomain.Thread)

  (** Source position of a point, as it appears in a standard location. *)
  module Position =
  struct
    type t = string * int * int (* file, line, column *)
    let of_loc (loc: location): t = (loc.file, loc.line, loc.column)
  end

  (** MHP information and must-held locks of each live context of each node.
      The locks are globally unique (concrete) and exclusively held: read locks are excluded. *)
  let node_states: (MHP.t * LockDomain.MustLockset.t) list NH.t Lazy.t = lazy (
    let table = NH.create 113 in
    LHT.iter (fun ((n, _) as lvar) local ->
        if not (Spec.D.is_bot local) then (
          let mhp: MHP.t = {
            tid = R.ask_local lvar ~local CurrentThreadId;
            created = R.ask_local lvar ~local CreatedThreads;
            must_joined = R.ask_local lvar ~local MustJoinedThreads;
          }
          in
          let locks = R.ask_local lvar ~local MustLockset in
          NH.replace table n ((mhp, locks) :: Option.value (NH.find_opt table n) ~default:[])
        )
      ) lh;
    table
  )

  (** The live contexts of each node. *)
  let node_contexts: (EQSys.LVar.t * Spec.D.t) list NH.t Lazy.t = lazy (
    let table = NH.create 113 in
    LHT.iter (fun ((n, _) as lvar) local ->
        if not (Spec.D.is_bot local) then
          NH.replace table n ((lvar, local) :: Option.value (NH.find_opt table n) ~default:[])
      ) lh;
    table
  )

  let states_at n = Option.value (NH.find_opt (Lazy.force node_states) n) ~default:[]
  let mhps_at n = List.map fst (states_at n)

  (** Live statement nodes grouped by their statement location, for locations at which some node is exported.
      Several nodes can share a line and column (e.g., a for loop's initialization, condition and increment):
      a point denotes all of them, so facts must hold at all of them, including synthetic ones. *)
  let position_nodes: (Position.t, location * Node.t list) Hashtbl.t Lazy.t = lazy (
    let table = Hashtbl.create 113 in
    NH.iter (fun n _ ->
        match n with
        | Statement s when mhps_at n <> [] ->
          let position = Position.of_loc (CilLocation.get_stmtLoc s).loc in
          let (loc, nodes) = Option.value (Hashtbl.find_opt table position) ~default:(None, []) in
          let loc = match loc with
            | Some _ -> loc
            | None -> WitnessInvariant.location_location n
          in
          Hashtbl.replace table position (loc, n :: nodes)
        | _ -> ()
      ) (Lazy.force nh);
    let exported = Hashtbl.create 113 in
    Hashtbl.iter (fun position (loc, nodes) ->
        Option.iter (fun loc ->
            if Position.of_loc loc = position then
              Hashtbl.replace exported position (loc, nodes)
          ) loc
      ) table;
    exported
  )

  (** MHP information and must-held locks of each thread's visits to the nodes, soundly joined over the contexts
      with that thread. Contexts with unknown thread may contain visits of any thread, so they are joined for all threads. *)
  let thread_states nodes: (ThreadIdDomain.Thread.t * MHP.t * LockDomain.MustLockset.t) list =
    let states = List.concat_map states_at nodes in
    let unknown = List.exists (fun ((mhp: MHP.t), _) -> match mhp.tid with `Lifted _ -> false | _ -> true) states in
    let tids = List.sort_uniq ThreadIdDomain.Thread.compare (List.filter_map (fun ((mhp: MHP.t), _) ->
        match mhp.tid with `Lifted tid -> Some tid | _ -> None
      ) states)
    in
    let join ((acc: MHP.t), acc_locks) ((mhp: MHP.t), locks): MHP.t * LockDomain.MustLockset.t = ({
        tid = acc.tid;
        created = ConcDomain.ThreadSet.join acc.created mhp.created;
        must_joined = ConcDomain.FiniteMustThreadSet.join acc.must_joined mhp.must_joined; (* join of must set is intersection *)
      }, LockDomain.MustLockset.join acc_locks locks) (* join of must set is intersection *)
    in
    List.filter_map (fun tid ->
        let relevant = List.filter (fun ((mhp: MHP.t), _) ->
            match mhp.tid with `Lifted tid' -> ThreadIdDomain.Thread.equal tid tid' | _ -> true
          ) states
        in
        match relevant with
        | [] -> None
        | (mhp, locks) :: rest ->
          let mhp_tid = if unknown then ThreadIdDomain.ThreadLifted.top () else `Lifted tid in
          let (mhp, locks) = List.fold_left join ({mhp with tid = mhp_tid}, locks) rest in
          Some (tid, mhp, locks)
      ) tids

  (** The unique thread create call at a thread ID's creation node, if it directly starts [entry]. *)
  let thread_create_location (node: Node.t) (entry: varinfo) =
    let rec is_entry = function
      | CastE (_, _, e) -> is_entry e
      | AddrOf (Var v, NoOffset) | Lval (Var v, NoOffset) -> CilType.Varinfo.equal v entry
      | _ -> false
    in
    match node with
    | Statement {skind = Instr instrs; _} ->
      let creates = List.filter_map (function
          | Call (_, Lval (Var f, NoOffset), args, loc, eloc) ->
            begin match (LibraryFunctions.find ~nowarn:true f).special args with
              | ThreadCreate {start_routine; multiple; _} -> Some (f, start_routine, multiple, Cilfacade.eloc_fallback ~eloc ~loc)
              | _ -> None
            end
          | _ -> None
        ) instrs
      in
      begin match creates with
        | [(f, start_routine, false, loc)] when is_entry start_routine -> Some (f, loc)
        | _ -> None
      end
    | _ -> None

  (** An exportable position visited by an exported thread, with the soundly joined MHP information and must-held
      locks at all the position's nodes of each of the Goblint thread IDs that the thread's selector denotes. *)
  type candidate = {
    loc: location;
    nodes: Node.t list;
    fundec: fundec;
    thread: string;
    states: (ThreadIdDomain.Thread.t * MHP.t * LockDomain.MustLockset.t) list;
  }

  (** Lists of thread creations, e.g., of a thread ID and its ancestors. *)
  module Creations = Hashtbl.Make (Printable.Liszt (ThreadIdDomain.FunNode))

  (** An access to a global, with the locks held and the MHP information of the threads that may make it.
      If main makes it, [main_positions] are its positions in the functions that main calls once (see [initialized]):
      the function's vid, a node on whose outgoing edges it may be made, and whether it is made inside a call there. *)
  type located_access = {
    held: LockDomain.MustLockset.t;
    main_positions: (int * Node.t * [`Edge | `Inside]) list option;
    mhps: MHP.t list;
  }

  (** A marker in a function at the boundary before or after the statement beginning on a line. [m_entry] is the node
      that all edges entering the line target, and [m_start] the node whose outgoing edges may be taken after the
      marker: [m_entry] before the statement, and the node that all edges leaving the line target after it. *)
  type marker = {
    m_loc: location;
    m_after: bool;
    m_fundec: fundec;
    m_line: string * int;
    m_entry: Node.t;
    m_start: Node.t;
  }

  let concurrency_details () =
    let main_entry = Option.value (List.nth_opt (GobConfig.get_string_list "mainfun") 0) ~default:"main" in
    let thread_fields = Hashtbl.create 17 in
    let point_fields = Hashtbl.create 17 in

    (* Thread selectors, for paths of direct thread create calls without creation indices from main, each naming its
       entry function and at a different site. A history thread ID is the path of its creations: a unique one is the
       path of its creation chain, i.e., each its parent's first creation at its site. Goblint gives later creations at
       a site the non-unique ID of the parent and that creation (a class), and a thread that a non-unique one creates
       the non-unique ID of the same prefix and the creations after it as a set. Such an ID thus denotes the threads of
       every path of its prefix followed by its set, in any order (and more: e.g., also threads created at the sites
       of the class by threads of the class). A step of a path is the first creation (instance 0) at its site by the
       singleton parent, unless the class of that step exists: then, and below any class, it is all creations at the
       site by each parent (instance "all"), which would overlap an instance 0. A path is exported if a unique ID or a
       class is its own path. A singleton selector denotes the thread of its unique ID only, a class those of all IDs
       of its path's prefixes and sets, whose facts must hold for all of them. Nothing else is exported. *)
    let split tid = (* the prefix (from main) and the set of further creations *)
      match ThreadIdDomain.Thread.creation_chain tid, ThreadIdDomain.Thread.creations tid with
      | Some chain, Some creations -> Some (chain, List.sort ThreadIdDomain.FunNode.compare (BatList.drop (List.length chain) creations))
      | _ -> None
    in
    let classes = Creations.create 17 in
    let paths = Creations.create 17 in
    NH.iter (fun _ states ->
        List.iter (fun ((mhp: MHP.t), _) ->
            match mhp.tid with
            | `Lifted tid ->
              begin match split tid with
                | Some (chain, []) -> Creations.replace paths chain ()
                | Some (chain, [creation]) ->
                  Creations.replace classes (chain @ [creation]) ();
                  Creations.replace paths (chain @ [creation]) ()
                | _ -> ()
              end
            | _ -> ()
          ) states
      ) (Lazy.force node_states);
    (* The selector of a path: its ID, entry function, whether it is a singleton, and the selectors of it and its prefixes. *)
    let path_selectors = Creations.create 17 in
    let rec path_selector path =
      match Creations.find_opt path_selectors path with
      | Some r -> r
      | None ->
        let r =
          match List.rev path with
          | [(root, None)] when String.equal root.vname main_entry -> Some ("main", root, true, [])
          | ((entry, Some (node, None)) as creation) :: rev_parent when not (List.exists (ThreadIdDomain.FunNode.equal creation) rev_parent) ->
            begin match path_selector (List.rev rev_parent), thread_create_location node entry with
              | Some (parent, _, parent_singleton, selectors), Some (create, loc) ->
                Option.map (fun site ->
                    let singleton = parent_singleton && not (Creations.mem classes path) in
                    let id = sanitize_id (Printf.sprintf "%s_%s_%d_%d%s" parent entry.vname loc.line loc.column (if singleton then "" else "_all")) in
                    let selector = `O [
                        ("kind", `String "spawn"); ("entry", `String entry.vname);
                        ("parent", `String parent); ("site", site);
                        ("instance", if singleton then Concurrency.yaml_int 0 else `String "all");
                      ]
                    in
                    (id, entry, singleton, (id, selector) :: selectors)
                  ) (Concurrency.call_anchor loc create.vname)
              | _ -> None
            end
          | _ -> None (* a creation index is a may-counter, not an ordinal *)
        in
        Creations.replace path_selectors path r;
        r
    in
    let class_paths = lazy (Creations.fold (fun path () acc ->
        match path_selector path with
        | Some (_, _, false, _) -> path :: acc
        | _ -> acc
      ) paths [])
    in
    let thread_ids: (string * varinfo * bool) list TH.t = TH.create 17 in
    let thread_id tid =
      match TH.find_opt thread_ids tid with
      | Some r -> r
      | None ->
        let paths = match split tid with
          | Some (chain, []) -> [chain]
          | Some (prefix, set) ->
            List.filter (fun path ->
                List.length path = List.length prefix + List.length set &&
                List.for_all2 ThreadIdDomain.FunNode.equal prefix (BatList.take (List.length prefix) path) &&
                List.for_all2 ThreadIdDomain.FunNode.equal set (List.sort ThreadIdDomain.FunNode.compare (BatList.drop (List.length prefix) path))
              ) (Lazy.force class_paths)
          | None -> []
        in
        let r = List.filter_map (fun path ->
            Option.map (fun (id, entry, singleton, selectors) ->
                List.iter (fun (id, selector) -> Hashtbl.replace thread_fields id selector) selectors;
                (id, entry, singleton)
              ) (path_selector path)
          ) paths
        in
        TH.replace thread_ids tid r;
        r
    in

    (* A point at a location accepted by Concurrency.is_point_location. *)
    let point ?(after=false) ~thread (loc: location) nodes =
      let id = sanitize_id (Printf.sprintf "%s_%s_%d_%d" thread (if after then "after" else "at") loc.line loc.column) in
      let function_ = (Node.find_fundec (List.hd nodes)).svar.vname in
      Hashtbl.replace point_fields id (`O [
          ("thread", `String thread); ("side", `String (if after then "after" else "before"));
          ("location", `O [
              ("file_name", `String loc.file); ("line", Concurrency.yaml_int loc.line);
              ("column", Concurrency.yaml_int loc.column); ("function", `String function_);
            ]);
        ]);
      id
    in

    (* Candidate points: exportable positions in a single function, for each exported thread visiting them,
       with the MHP information and must-held locks of the visits of each thread ID of the thread. *)
    let candidates = Hashtbl.fold (fun _ (loc, nodes) acc ->
        match List.sort_uniq CilType.Fundec.compare (List.map Node.find_fundec nodes) with
        | [fundec] when Concurrency.is_point_location loc ->
          let threads = Hashtbl.create 3 in
          List.iter (fun ((tid, _, _) as state) ->
              List.iter (fun (thread, _, _) ->
                  Hashtbl.replace threads thread (state :: Option.value (Hashtbl.find_opt threads thread) ~default:[])
                ) (thread_id tid)
            ) (thread_states nodes);
          Hashtbl.fold (fun thread states acc -> {loc; nodes; fundec; thread; states} :: acc) threads acc
        | _ -> acc
      ) (Lazy.force position_nodes) []
    in
    let compare_loc (a: location) (b: location) = compare (a.file, a.line, a.column) (b.file, b.line, b.column) in
    let compare_candidate a b = match compare_loc a.loc b.loc with 0 -> String.compare a.thread b.thread | c -> c in
    let candidates = List.sort compare_candidate candidates in
    let candidate_point c = point ~thread:c.thread c.loc c.nodes in

    (* Two candidates' visits are ordered by happens-before if, for each pair of their thread IDs, Goblint's MHP
       information orders them (thread creation and joins), or both threads must exclusively hold a common concrete
       lock there. *)
    let ordered a b =
      let module Locks = LockDomain.MustLockset in
      List.for_all (fun (_, mhp_a, locks_a) ->
          List.for_all (fun (_, mhp_b, locks_b) ->
              not (MHP.may_happen_in_parallel mhp_a mhp_b) ||
              not (Locks.is_all locks_a || Locks.is_all locks_b || Locks.is_empty (Locks.join locks_a locks_b)) (* join of must sets is intersection *)
            ) b.states
        ) a.states
    in
    let not_mhp_facts = Hashtbl.create 17 in
    let add_not_mhp a b =
      let (a, b) = if compare_candidate a b <= 0 then (a, b) else (b, a) in
      Hashtbl.replace not_mhp_facts (candidate_point a, candidate_point b) (a, b)
    in

    (* must_joined: the first point (in source order) of each thread at which a singleton thread is must-joined
       by all the thread's IDs. *)
    let joined = Hashtbl.create 17 in
    List.iter (fun c ->
        let must_joined = List.fold_left (fun acc (_, (mhp: MHP.t), _) ->
            Some (Option.fold ~none:mhp.must_joined ~some:(ConcDomain.FiniteMustThreadSet.join mhp.must_joined) acc) (* join of must sets is intersection *)
          ) None c.states
        in
        Option.iter (ConcDomain.FiniteMustThreadSet.iter (fun ft ->
            let target = ThreadIdDomain.Thread ft in
            match thread_id target with
            | [(target_id, entry, true)] when not (String.equal target_id c.thread || Hashtbl.mem joined (c.thread, target_id)) ->
              Hashtbl.replace joined (c.thread, target_id) (c, entry)
            | _ -> ()
          )) must_joined
      ) candidates;
    let joined = List.sort (fun (a, _) (b, _) -> compare a b) (Hashtbl.fold (fun ids x acc -> (ids, x) :: acc) joined []) in
    let must_joined_facts = ref [] in
    List.iter (fun ((_, target_id), (c, entry)) ->
        must_joined_facts := (candidate_point c, target_id) :: !must_joined_facts;
        (* not_mhp: the first point of the joined thread in its entry function and the joined point. *)
        let start = List.find_opt (fun s ->
            String.equal s.thread target_id && CilType.Varinfo.equal s.fundec.svar entry
          ) candidates
        in
        match start with
        | Some start when ordered start c -> add_not_mhp start c
        | _ -> ()
      ) joined;

    (* Access events are recorded per node (target of the accessing edge), not per thread. *)
    let event_nodes = NH.create 113 in
    NH.iter (fun u _ ->
        NH.replace event_nodes u ();
        List.iter (fun (_, v) -> NH.replace event_nodes v ()) (FileCfg.Cfg.next u)
      ) (Lazy.force node_states);
    let node_events = NH.create 113 in
    NH.iter (fun v () ->
        let preds = List.map snd (FileCfg.Cfg.prev v) in
        let local = match List.find_opt (fun n -> states_at n <> []) (v :: preds) with
          | Some n -> R.local_node n
          | None -> Spec.D.bot ()
        in
        let events = R.ask_local_node v ~local MayAccessed in
        if not (AccessDomain.EventSet.is_empty events) then
          NH.replace node_events v (events, preds)
      ) event_nodes;
    let file_globals = Hashtbl.create 17 in
    List.iter (function
        | GVar (v, _, _) when not (Cil.isFunctionType v.vtype) && not (Concurrency.is_sync_object v) ->
          Hashtbl.replace file_globals v.vid ()
        | _ -> ()
      ) !Cilfacade.current_file.globals;
    (* Globals that an unknown pointer may point to, all others can only be accessed by name or through pointers
       whose targets Goblint tracks:
       - globals whose address may escape, see Concurrency.escaping_addresses;
       - globals with external linkage if the file uses a function or object of another source file, i.e., one that
         is neither defined nor known to be from a library: that source file may also take their address. With
         witness.yaml.concurrency.whole-program, there is no other source file: all of them are from libraries.

       A pointer to a field is assumed to only be used for accessing that field. *)
    let address_taken = Hashtbl.create 17 in (* the fields, with multiple bindings per global *)
    List.iter (fun ((v: varinfo), fields) ->
        if not (List.exists (List.equal Concurrency.Region.equal_step fields) (Hashtbl.find_all address_taken v.vid)) then
          Hashtbl.add address_taken v.vid fields
      ) (Concurrency.escaping_addresses !Cilfacade.current_file);
    let defined = Hashtbl.create 113 in
    List.iter (function
        | GVar (v, _, _) | GFun ({svar = v; _}, _) -> Hashtbl.replace defined v.vid ()
        | _ -> ()
      ) !Cilfacade.current_file.globals;
    let is_library (v: varinfo) =
      if Cil.isFunctionType v.vtype then LibraryFunctions.has_desc v else LibraryFunctions.is_std_global v
    in
    let uses_other_files = ref false in
    if not (GobConfig.get_bool "witness.yaml.concurrency.whole-program") then
      Cil.visitCilFileSameGlobals (object
        inherit Cil.nopCilVisitor
        method! vvrbl v =
          if v.vglob && not (Hashtbl.mem defined v.vid) && not (is_library v) then uses_other_files := true;
          SkipChildren
      end) !Cilfacade.current_file;
    let may_point_to (v: varinfo) =
      if Concurrency.allocation v <> None then [[]] (* pointers to allocations are kept in memory *)
      else if !uses_other_files && v.vstorage <> Static then [[]]
      else Hashtbl.find_all address_taken v.vid
    in
    let may_be_pointed_to v = may_point_to v <> [] in

    (* not_mhp: pairs of candidates of different threads whose statements may access a common global of the
       file, at least one of them writing it, if their visits are ordered. The statements' accesses are the
       events at the successors of their nodes: an over-approximation that only selects the pairs. *)
    let candidate_accesses c =
      let table = Hashtbl.create 7 in
      List.iter (fun n ->
          List.iter (fun (_, v) ->
              match NH.find_opt node_events v with
              | Some ((`Lifted _ as events), _) ->
                AccessDomain.EventSet.iter (fun ({var_opt; kind; _}: AccessDomain.Event.t) ->
                    match kind, var_opt with
                    | (Read | Write | Free), Some global when Hashtbl.mem file_globals global.vid ->
                      let write = match kind with Read -> false | _ -> true in
                      Hashtbl.replace table global.vid (write || Option.value (Hashtbl.find_opt table global.vid) ~default:false)
                    | _ -> ()
                  ) events
              | _ -> ()
            ) (FileCfg.Cfg.next n)
        ) c.nodes;
      table
    in
    let accessing = List.filter_map (fun c ->
        let accesses = candidate_accesses c in
        if Hashtbl.length accesses = 0 then None else Some (c, accesses)
      ) candidates
    in
    let rec add_conflicting = function
      | [] -> ()
      | (a, accesses_a) :: rest ->
        List.iter (fun (b, accesses_b) ->
            let conflicting = Hashtbl.fold (fun vid write_a conflicting ->
                conflicting || match Hashtbl.find_opt accesses_b vid with
                | Some write_b -> write_a || write_b
                | None -> false
              ) accesses_a false
            in
            if not (String.equal a.thread b.thread) && conflicting && ordered a b then
              add_not_mhp a b
          ) rest;
        add_conflicting rest
    in
    add_conflicting accessing;

    let not_mhp_facts = List.sort (fun (_, (a, b)) (_, (a', b')) ->
        match compare_candidate a a' with 0 -> compare_candidate b b' | c -> c
      ) (Hashtbl.fold (fun ids x acc -> (ids, x) :: acc) not_mhp_facts [])
    in
    let thread_facts =
      List.mapi (fun i (at, thread) ->
          `O [
            ("id", `String (Printf.sprintf "must_joined_%d" (i + 1)));
            ("predicate", `String "must_joined"); ("during", `String "whole");
            ("at", `String at); ("thread", `String thread);
          ]
        ) (List.rev !must_joined_facts)
      @ List.mapi (fun i ((left, right), _) ->
          `O [
            ("id", `String (Printf.sprintf "not_mhp_%d" (i + 1)));
            ("predicate", `String "not_mhp"); ("during", `String "whole");
            ("left", `String left); ("right", `String right);
          ]
        ) not_mhp_facts
    in

    (* accesses: may-access kinds of each exported non-main thread to each global of the file.
       All events at a node are attributed to every thread reaching it or one of its predecessors
       (whose edge may lead into a dead state), and events at nodes with unknown thread to all threads.
       An access through an unknown pointer may reach any global that may be pointed to, so it suppresses
       the thread's facts for those globals only; an unknown set of events suppresses all of its facts. *)
    let events_of_thread = TH.create 17 in
    let events_of_unknown = ref [] in
    NH.iter (fun v (events, preds) ->
        let tids = List.concat_map (fun n -> List.map (fun (mhp: MHP.t) -> mhp.tid) (mhps_at n)) (v :: preds) in
        List.iter (function
            | `Lifted tid -> TH.replace events_of_thread tid (events :: Option.value (TH.find_opt events_of_thread tid) ~default:[])
            | `Top | `Bot -> events_of_unknown := events :: !events_of_unknown
          ) tids
      ) node_events;
    let events_of_selector = Hashtbl.create 17 in
    TH.iter (fun tid events ->
        if not (ThreadIdDomain.Thread.is_main tid) then
          List.iter (fun (thread, _, _) ->
              Hashtbl.replace events_of_selector thread (events @ Option.value (Hashtbl.find_opt events_of_selector thread) ~default:[])
            ) (thread_id tid)
      ) events_of_thread;
    let accesses = Hashtbl.fold (fun thread events acc ->
        let kinds = Hashtbl.create 7 in
        let unknown_pointer = ref false in
        let known = List.for_all (fun events ->
            match events with
            | `Top -> false
            | `Lifted _ ->
              AccessDomain.EventSet.iter (fun ({var_opt; kind; atomic; _}: AccessDomain.Event.t) ->
                  match kind, var_opt with
                  | (Read | Write | Free), None -> unknown_pointer := true
                  | (Read | Write | Free), Some global -> (* even at an unknown offset, it accesses only this object *)
                    if Hashtbl.mem file_globals global.vid then (
                      let access_kind = match kind, atomic with
                        | Read, false -> "read"
                        | Read, true -> "atomic_read"
                        | Write, false -> "write"
                        | Write, true -> "atomic_write"
                        | _, _ -> "end_lifetime"
                      in
                      let global_kinds = Option.value (Hashtbl.find_opt kinds global.vid) ~default:(global, []) in
                      Hashtbl.replace kinds global.vid (global, access_kind :: snd global_kinds)
                    )
                  | (Call | Spawn), _ -> ()
                ) events;
              true
          ) (events @ !events_of_unknown)
        in
        if known then
          Hashtbl.fold (fun _ (global, kinds) acc ->
              if !unknown_pointer && may_be_pointed_to global then acc
              else (global, thread, List.sort_uniq String.compare kinds) :: acc
            ) kinds acc
        else
          acc
      ) events_of_selector []
    in
    let accesses = List.sort (fun (g1, t1, _) (g2, t2, _) -> compare (t1, g1.vname) (t2, g2.vname)) accesses in

    (* protects: for the largest regions of globals, whole objects or parts of structs, by the locks held at all
       accesses that may reach them. These include accesses before the first thread is created and accesses through
       unknown pointers. *)
    let events_known = NH.fold (fun _ (events, _) known -> known && not (AccessDomain.EventSet.is_top events)) node_events true in
    let is_access ({kind; _}: AccessDomain.Event.t) = match kind with
      | Read | Write | Free -> true
      | Call | Spawn -> false
    in
    (* The locks that protect an access: for a read, also an rwlock held for reading. *)
    let access_locks ({kind; locks; read_locks; _}: AccessDomain.Event.t) = match kind with
      | Read -> read_locks
      | _ -> locks
    in
    (* The offsets in the accessed variable of the per-element locks held at an access: of the lock in the same element
       as the accessed part, e.g., in the same instance of a struct, and whether it is held exclusively. The accessed
       part's offset in the element is a suffix of its offset in the variable, up to the values of indices. An index in
       the element's offset is the element that the access touches, the index of a per-element lock. [offset] is the
       access's offset, by default that of the event. *)
    let per_element_offsets ?offset ({offs_opt; per_element; _}: AccessDomain.Event.t) =
      let rec same_shape offset offset' =
        match offset, offset' with
        | NoOffset, NoOffset -> true
        | Field (f, offset), Field (f', offset') -> CilType.Fieldinfo.equal f f' && same_shape offset offset'
        | Index (_, offset), Index (_, offset') -> same_shape offset offset'
        | _ -> false
      in
      let rec prefix offset suffix =
        if same_shape offset suffix then Some NoOffset
        else match offset with
          | Field (f, offset) -> Option.map (fun p -> Field (f, p)) (prefix offset suffix)
          | Index (_, offset) -> Option.map (fun p -> Index (Cil.integer (Z.to_int Concurrency.each_index), p)) (prefix offset suffix)
          | NoOffset -> None
      in
      match (match offset with Some _ -> offset | None -> offs_opt), per_element with
      | _, `Top | None, _ -> [] (* never accessed *)
      | Some offset, per_element ->
        List.filter_map (fun (access, lock, exclusive) ->
            Option.map (fun p -> (Cil.addOffset lock p, exclusive)) (prefix offset access)
          ) (AccessDomain.PerElementLocks.elements per_element)
    in
    let all_events = NH.fold (fun _ (events, _) acc ->
        match events with
        | `Top -> acc (* not events_known *)
        | `Lifted _ -> List.filter is_access (AccessDomain.EventSet.elements events) @ acc
      ) node_events []
    in
    (* Allocations: an object for each allocation node of Goblint's heap variables, except stack allocations, which
       all its heap variables represent. It has one generation if a single unique heap variable represents it, i.e.,
       a unique thread allocates there at most once. Its type is the struct whose fields the accesses to it and its
       locks name, an array of that struct if they name them in elements, else an array of bytes of the allocated size. Allocations of neither, or whose allocating call has
       no exact anchor, are not exported. *)
    Hashtbl.reset Concurrency.allocations;
    let heap_objects = Hashtbl.create 17 in (* the representative of each heap variable, by vid *)
    if events_known then (
      let by_node = NH.create 17 in
      List.iter (fun (((tid, node, count): WrapperFunctionAnalysis.MallocWrapper.ThreadNode.t), (v: varinfo)) ->
          if not (Cil.hasAttribute "stack_alloca" v.vattr) then NH.add by_node node (tid, count, v)
        ) (WrapperFunctionAnalysis.MallocWrapper.NodeVarinfoMap.bindings ());
      let names = Hashtbl.create 17 in
      let constant e = Option.bind (Cil.getInteger (Cil.constFold true e)) (fun z -> if Z.fits_int z then Some (Z.to_int z) else None) in
      let nodes = List.sort_uniq Node.compare (NH.fold (fun node _ acc -> node :: acc) by_node []) in
      List.iter (fun node ->
          let vars = NH.find_all by_node node in
          let vids = List.map (fun (_, _, (v: varinfo)) -> v.vid) vars in
          let rep = List.fold_left (fun (r: varinfo) (_, _, (v: varinfo)) -> if v.vid < r.vid then v else r) (let (_, _, v) = List.hd vars in v) vars in
          let many = match vars with
            | [(`Lifted tid, count, _)] -> WrapperFunctionAnalysis.MallocWrapper.UniqueCount.is_top count || not (ThreadIdDomain.Thread.is_unique tid)
            | _ -> true
          in
          let call = List.find_map (fun (edges, _) ->
              List.find_map (function
                  | (loc, Edge.Proc (_, Lval (Var f, NoOffset), args)) -> Some (loc, f, args)
                  | _ -> None
                ) edges
            ) (FileCfg.Cfg.next node)
          in
          let offsets =
            List.concat_map (fun ({var_opt; offs_opt; _} as event: AccessDomain.Event.t) ->
                match var_opt, offs_opt with
                | Some v, Some offset when List.mem v.vid vids -> offset :: List.map fst (per_element_offsets event)
                | _ -> []
              ) all_events
            @ List.concat_map (fun ({locks; read_locks; _}: AccessDomain.Event.t) ->
                List.filter_map (fun ((v, offset): LockDomain.MustLock.t) ->
                    if List.mem v.vid vids then Some (Offset.Z.to_cil offset) else None
                  ) (LockDomain.MustLockset.elements locks @ LockDomain.MustLockset.elements read_locks)
              ) all_events
          in
          match call with
          | Some (loc, f, args) ->
            let bytes = match (LibraryFunctions.find ~nowarn:true f).special args with
              | Malloc size | Realloc {size; _} -> constant size
              | Calloc {count; size} -> Option.bind (constant count) (fun count -> Option.map (( * ) count) (constant size))
              | _ -> None (* a wrapper *)
              | exception _ -> None
            in
            let bytes_type = Option.map (fun bytes -> TArray (Cil.charType, Some (Cil.integer bytes), [])) bytes in
            (* The struct whose member an offset names first, in the allocation or in an element of it. *)
            let heads = List.filter_map (function
                | Field (f, _) -> Some (`Struct f.fcomp)
                | Index (_, Field (f, _)) -> Some (`Elements f.fcomp)
                | Index (_, Index _) -> Some `Other
                | Index (_, NoOffset) | NoOffset -> None (* the whole allocation, or a whole element *)
              ) offsets
            in
            let comps = List.sort_uniq CilType.Compinfo.compare (List.filter_map (function `Struct ci | `Elements ci -> Some ci | `Other -> None) heads) in
            let typ = match comps with
              | [ci] when not (List.mem `Other heads) ->
                let t = TComp (ci, []) in
                if List.exists (function `Elements _ -> true | _ -> false) heads then
                  match (try Some (Cilfacade.bytesSizeOf t) with SizeOfError _ -> None), bytes with
                  | Some size, Some bytes when size > 0 && bytes >= size && bytes mod size = 0 -> Some (TArray (t, Some (Cil.integer (bytes / size)), []))
                  | Some size, None when size > 0 -> Some (TArray (t, None, [])) (* of unknown length *)
                  | _ -> bytes_type
                else
                  begin match bytes with
                    | Some bytes when (try Cil.bitsSizeOf t > 8 * bytes with SizeOfError _ -> true) -> bytes_type
                    | _ -> Some t
                  end
              | _ -> bytes_type
            in
            begin match typ, Concurrency.call_anchor loc f.vname with
              | Some typ, Some site ->
                let name = Printf.sprintf "alloc_%d_%d" loc.line loc.column in
                let name = if Hashtbl.mem names name then Printf.sprintf "%s_%d" name rep.vid else name in
                Hashtbl.replace names name ();
                Hashtbl.replace Concurrency.allocations rep.vid {var = rep; name; site; many; bytes; typ};
                List.iter (fun vid -> Hashtbl.replace heap_objects vid rep) vids
              | _ -> ()
            end
          | None -> ()
        ) nodes
    );
    (* The object of a variable: a global, or the representative of an allocation. *)
    let object_of (v: varinfo) = Option.value (Hashtbl.find_opt heap_objects v.vid) ~default:v in
    (* The locks that protect an access also include the per-element locks in its object, which are per-instance locks
       in an allocation of many generations. A read is protected by a mutex or an rwlock, a write only by one held
       exclusively. *)
    let access_locks (event: AccessDomain.Event.t) =
      let rec z_offset: offset -> Offset.Z.t option = function
        | NoOffset -> Some `NoOffset
        | Field (f, offset) -> Option.map (fun offset -> `Field (f, offset)) (z_offset offset)
        | Index (e, offset) when Concurrency.is_each_index e -> Option.map (fun offset -> `Index (Concurrency.each_index, offset)) (z_offset offset)
        | Index _ -> None
      in
      match event.var_opt with
      | Some v ->
        let v = object_of v in
        let offset = Option.map (Concurrency.normalize_offset v) event.offs_opt in
        List.fold_left (fun locks (offset, exclusive) ->
            let kind = Option.bind (Concurrency.offset_type (Concurrency.object_type v) (Concurrency.first_element offset)) Concurrency.lock_kind in
            match kind, z_offset offset with
            | Some _, Some offset when exclusive || event.kind = Read -> LockDomain.MustLockset.add (v, offset) locks
            | _ -> locks
          ) (access_locks event) (per_element_offsets ?offset event)
      | None -> access_locks event
    in
    (* The accesses to a global of the given access events, as the accessed fields and the locks held. *)
    let accesses_to events =
      let direct = Hashtbl.create 113 in
      let unknown = ref None in (* the locks held at all accesses through unknown pointers *)
      List.iter (fun ({var_opt; offs_opt; _} as event: AccessDomain.Event.t) ->
          let locks = access_locks event in
          match var_opt with
          | Some v ->
            let v = object_of v in
            Hashtbl.add direct v.vid (BatOption.map_default (Concurrency.Region.accessed_fields v) [] offs_opt, locks)
          | None -> unknown := Some (BatOption.map_default (LockDomain.MustLockset.join locks) locks !unknown) (* join of must set is intersection *)
        ) events;
      fun (global: varinfo) ->
        Hashtbl.find_all direct global.vid
        @ BatOption.map_default (fun locks -> List.map (fun fields -> (fields, locks)) (may_point_to global)) [] !unknown
    in
    let protected_fields events =
      if events_known then
        let accesses_to = accesses_to events in
        fun global -> Concurrency.protected_fields global (accesses_to global)
      else
        fun _ -> []
    in
    let protected = List.concat_map (protected_fields all_events) (Concurrency.objects ()) in
    (* Whether a region is protected by the lock according to some facts, possibly as a part of a larger region. *)
    let covers facts ((global, fields): Concurrency.Region.t) lock =
      List.exists (fun ((global', fields'), lock') ->
          CilType.Varinfo.equal global global' && Concurrency.Region.is_prefix fields' fields && String.equal (Concurrency.Lock.name lock) (Concurrency.Lock.name lock')
        ) facts
    in

    (* The live nodes of main's function, with the mode in which main visits them, and the feasible edges between them. *)
    let contexts n = Option.value (NH.find_opt (Lazy.force node_contexts) n) ~default:[] in
    let mode n =
      match contexts n with
      | [] -> `Dead
      | contexts ->
        let modes = List.map (fun (lvar, local) ->
            match R.ask_local lvar ~local CurrentThreadId with
            | `Lifted tid when ThreadIdDomain.Thread.is_main tid ->
              if R.ask_local lvar ~local (MustBeSingleThreaded {since_start = false}) then `Single else `Multi
            | _ -> `Mixed
          ) contexts
        in
        if List.for_all ((=) `Single) modes then `Single
        else if List.for_all ((=) `Multi) modes then `Multi
        else `Mixed
    in
    let in_main n = String.equal (Node.find_fundec n).svar.vname main_entry in
    let main_nodes = NH.fold (fun n _ acc -> if in_main n then n :: acc else acc) (Lazy.force node_contexts) [] in
    let modes = NH.create 64 in
    List.iter (fun n -> NH.replace modes n (mode n)) main_nodes;
    let mode n = Option.value (NH.find_opt modes n) ~default:`Dead in
    let entry_node = List.find_opt (function Node.FunctionEntry _ -> true | _ -> false) main_nodes in
    (* Feasible edges to live nodes: a branch is infeasible if its condition has the other truth value in all contexts. *)
    let feasible = NH.create 64 in
    let successors u =
      match NH.find_opt feasible u with
      | Some edges -> edges
      | None ->
        let edges = List.filter (fun (edges, v) ->
            contexts v <> [] && List.for_all (fun (_, (edge: Edge.t)) ->
                match edge with
                | Test (exp, branch) ->
                  List.exists (fun (lvar, local) ->
                      match Queries.ID.to_bool (R.ask_local lvar ~local (EvalInt exp)) with
                      | Some value -> value = branch
                      | None -> true
                    ) (contexts u)
                | _ -> true
              ) edges
          ) (FileCfg.Cfg.next u)
        in
        NH.replace feasible u edges;
        edges
    in
    let line_of = function
      | Node.Statement s -> let loc = (CilLocation.get_stmtLoc s).loc in Some (loc.file, loc.line)
      | _ -> None
    in
    let on_line line n = line_of n = Some line in
    (* The live nodes of each function, by vid. *)
    let function_nodes = lazy (
      let table = Hashtbl.create 113 in
      NH.iter (fun n _ -> Hashtbl.add table (Node.find_fundec n).svar.vid n) (Lazy.force node_contexts);
      table
    )
    in
    let nodes_of (fundec: fundec) = Hashtbl.find_all (Lazy.force function_nodes) fundec.svar.vid in
    (* The nodes reachable from some nodes by feasible edges, including these nodes, avoiding some nodes. *)
    let reachable ?(avoid=fun _ -> false) starts =
      let seen = NH.create 64 in
      let rec visit u =
        if not (NH.mem seen u) && not (avoid u) then (
          NH.replace seen u ();
          List.iter (fun (_, v) -> visit v) (successors u)
        )
      in
      List.iter visit starts;
      seen
    in
    (* The feasible edges entering each line of a function from elsewhere, as their sources and targets. *)
    let line_entries_of = Hashtbl.create 17 in
    let line_entries (fundec: fundec) =
      match Hashtbl.find_opt line_entries_of fundec.svar.vid with
      | Some table -> table
      | None ->
        let table = Hashtbl.create 64 in
        List.iter (fun u ->
            List.iter (fun (_, v) ->
                match line_of v with
                | Some line when not (on_line line u) -> Hashtbl.add table line (u, v)
                | _ -> ()
              ) (successors u)
          ) (nodes_of fundec);
        Hashtbl.replace line_entries_of fundec.svar.vid table;
        table
    in
    (* A marker at a line: its location at the line's first token and the node that the edges entering the line target.
       A marker at a line denotes the boundary before the statement at its first token. That statement, even a macro
       expansion, is entered by edges from outside the line, so its visits are the feasible edges entering the line
       from elsewhere, which must all target the same node, except for those that enter it again after it, i.e.,
       whose sources are reachable from that node, e.g., from the body of a for loop to its increment. Feasibility
       excludes, e.g., the back edge of a do-while(0) loop from a CHECK-style macro, which is inside the line anyway. *)
    let marker fundec ((file, line_number) as line) =
      let entries = Hashtbl.find_all (line_entries fundec) line in
      let entry = match List.sort_uniq Node.compare (List.map snd entries) with
        | [n] -> [n]
        | targets ->
          List.filter (fun n ->
              let reached = reachable [n] in
              List.for_all (fun (u, v) -> Node.equal v n || NH.mem reached u) entries
            ) targets
      in
      match Concurrency.line_start_column file line_number, entry with
      | Some column, [n] when not (Concurrency.line_starts_with_brace file line_number) ->
        let loc = match n with
          | Node.Statement s -> (CilLocation.get_stmtLoc s).loc
          | _ -> assert false (* on the line *)
        in
        Some ({loc with column}, n)
      | _ -> None
    in
    let main_marker line = match entry_node with
      | Some (Node.FunctionEntry fundec) -> marker fundec line
      | _ -> None
    in
    let defined = Hashtbl.create 17 in
    List.iter (function GFun (fd, _) -> Hashtbl.replace defined fd.svar.vid fd | _ -> ()) !Cilfacade.current_file.globals;

    (* shared: the multi-threaded phase of main, as an interval epoch of main from before the line on which main
       starts its threads to before the first line on which it is single-threaded again after joining them.
       On all paths of main's function, markers must alternate, starting with the entry marker.
       The window contains the events of other threads and those of main after an entry and before the next exit
       marker visit. These are all accesses in multi-threaded mode, which includes all accesses of other threads, and
       main's accesses in single-threaded mode in the window: after the entry marker and before the spawn, and after
       the last join and before the exit marker. *)
    let shared =
      let transitions from into = List.concat_map (fun u ->
          if mode u = from then List.filter_map (fun (_, v) -> if mode v = into then Some (u, v) else None) (successors u) else []
        ) main_nodes
      in
      (* The entry marker: at the line of every statement from which main becomes multi-threaded. *)
      let entry_marker =
        match List.sort_uniq compare (List.filter_map (fun (u, _) -> line_of u) (transitions `Single `Multi)) with
        | [line] -> Option.map (fun (loc, n) -> (line, loc, n)) (main_marker line)
        | _ -> None
      in
      (* Exit marker candidates: the lines reached after a join in single-threaded mode, nearest first,
         if main is single-threaded at all their nodes. *)
      let exit_candidates =
        let seen = NH.create 17 in
        let queue = Queue.create () in
        let visit v = if not (NH.mem seen v) then (NH.replace seen v (); Queue.add v queue) in
        List.iter (fun (_, v) -> visit v) (transitions `Multi `Single);
        let lines = ref [] in
        while not (Queue.is_empty queue) do
          let v = Queue.pop queue in
          Option.iter (fun line -> if not (List.mem line !lines) then lines := line :: !lines) (line_of v);
          List.iter (fun (_, w) -> if mode w = `Single then visit w) (successors v)
        done;
        List.filter (fun line -> List.for_all (fun n -> not (on_line line n) || mode n = `Single) main_nodes) (List.rev !lines)
      in
      (* If the markers alternate, whether each node's outgoing edges may lie in an open activation. *)
      let alternate entry (b_line, b) (z_line, z) =
        let closed = 1 and opened = 2 in
        let states = NH.create 64 in
        let queue = Queue.create () in
        let state n = Option.value (NH.find_opt states n) ~default:0 in
        let add n s = if s lor state n <> state n then (NH.replace states n (s lor state n); Queue.add n queue) in
        let error = ref false in
        add entry closed;
        while not (Queue.is_empty queue) do
          let u = Queue.pop queue in
          List.iter (fun (_, v) ->
              let s = state u in
              if Node.equal v b && not (on_line b_line u) then (if s land opened <> 0 then error := true; add v opened)
              else if Node.equal v z && not (on_line z_line u) then (if s land closed <> 0 then error := true; add v closed)
              else add v s
            ) (successors u)
        done;
        if !error || List.exists (fun n -> state n = 0) main_nodes then None
        else Some (fun n -> state n land opened <> 0)
      in
      (* Accesses of main in single-threaded mode in an open activation, or None if it may access any global there. *)
      let uncovered is_open =
        let uncovered = ref [] in
        let any = ref false in
        List.iter (fun u ->
            if is_open u then
              List.iter (fun (edges, v) ->
                  if mode u = `Single || mode v = `Single then (
                    List.iter (fun (_, (edge: Edge.t)) ->
                        match edge with
                        | Proc (_, Lval (Var f, NoOffset), args) when not (Hashtbl.mem defined f.vid) ->
                          (* Library accesses are events at v, but pthread_once calls its init routine. *)
                          begin match (LibraryFunctions.find ~nowarn:true f).special args with
                            | Once _ -> any := true
                            | _ -> ()
                            | exception _ -> any := true
                          end
                        | Proc _ -> any := true (* accesses in callees are not events of this function *)
                        | _ -> ()
                      ) edges;
                    match NH.find_opt node_events v with
                    | Some ((`Lifted _ as events), _) ->
                      uncovered := List.filter is_access (AccessDomain.EventSet.elements events) @ !uncovered
                    | Some _ -> any := true
                    | None -> ()
                  )
                ) (successors u)
          ) main_nodes;
        if !any then None else Some !uncovered
      in
      match entry_node, entry_marker with
      | Some entry, Some (b_line, entry_loc, b) when not (List.exists (fun n -> mode n = `Mixed) main_nodes) ->
        let exit_marker = List.find_map (fun z_line ->
            if z_line = b_line then None
            else
              Option.bind (main_marker z_line) (fun (exit_loc, z) ->
                  Option.map (fun is_open -> (exit_loc, z, is_open)) (alternate entry (b_line, b) (z_line, z))
                )
          ) exit_candidates
        in
        Option.bind exit_marker (fun (exit_loc, z, is_open) ->
            let in_window = match uncovered is_open with
              | None -> []
              | Some uncovered ->
                let multi = List.filter (fun ({multi; _}: AccessDomain.Event.t) -> multi) all_events in
                List.concat_map (protected_fields (uncovered @ multi)) (Concurrency.objects ())
            in
            match List.filter (fun (region, lock) -> not (covers protected region lock)) in_window with
            | [] -> None
            | protected ->
              let entry_point = point ~thread:"main" entry_loc [b] in
              let exit_point = point ~thread:"main" exit_loc [z] in
              Some (`O [
                  ("kind", `String "interval"); ("thread", `String "main");
                  ("entry", `String entry_point); ("exit", `String exit_point);
                  ("bindings", `A []);
                ], protected)
          )
      | _ -> None
    in
    let shared_protected = match shared with Some (_, protected) -> protected | None -> [] in

    (* initialized: interval epochs of main for regions that main accesses without the lock, e.g., to initialize or
       destroy them, while other threads always hold the lock when accessing them. Such an epoch starts at an entry
       point b after which main accesses the region only with the lock and may end at an exit point z after which it
       accesses the region without the lock again, even if main never joins the other threads or starts some before b.
       The window E(b,z) contains all events that neither happen before b nor after z. The entry point is in main or in
       a function that main calls once: a function whose only call is a direct one, made at most once per call of a
       function that main calls once, starting with main, and that is neither used as a value nor callable from other
       source files. None of them may call setjmp. Then main visits b at most once, and also z, which is in b's
       function, after b on every path.
       An access in such a function g is made on a feasible edge entering its node, and one in a callee on a call edge
       in g that may lead to it: these are its positions in g. An access of main is outside the window if each of its
       positions is: in b's function, before b or after z; in a function on the call chain to b's function, inside the
       call on the chain, before that call, or after it, if every path from b to the return of b's function passes z.
       An access is main's if it is made single-threaded or at a node that only main reaches.
       Of the windows that exclude all accesses of main without the lock, the one with the most nodes of the functions
       on its call chain is chosen: this prefers a window from after the initialization to the end of the execution,
       or to the destruction, over, e.g., one after main destroys a region. A window is not used if all threads making
       the other accesses are joined at its entry or not yet started at its exit. *)
    let initialized =
      match entry_node with
      | Some (Node.FunctionEntry main_fundec) when events_known ->
        (* The defined functions that a node's call edges may call, or None if they may call any. A pthread_once
           call calls its init routine in the same thread. *)
        let callees u =
          let functions fexp =
            match fexp with
            | Lval (Var f, NoOffset) -> Some [f.vid]
            | _ ->
              let targets = List.map (fun (lvar, local) -> R.ask_local lvar ~local (EvalFunvar fexp)) (contexts u) in
              if List.exists (fun ad -> Queries.AD.is_top ad || Queries.AD.mem Queries.AD.Addr.UnknownPtr ad) targets then None
              else Some (List.concat_map (fun ad -> List.map (fun (f: varinfo) -> f.vid) (Queries.AD.to_var_may ad)) targets)
          in
          let append vids = Option.map (fun vids' -> vids' @ vids) in
          List.fold_left (fun acc (edges, _) ->
              List.fold_left (fun acc (_, (edge: Edge.t)) ->
                  match acc, edge with
                  | None, _ -> None
                  | Some vids, Proc (_, (Lval (Var f, NoOffset) as fexp), args) when not (Hashtbl.mem defined f.vid) ->
                    begin match (LibraryFunctions.find ~nowarn:true f).special args with
                      | Once {init_routine; _} -> append vids (functions init_routine)
                      | _ -> append vids (functions fexp)
                      | exception _ -> None
                    end
                  | Some vids, Proc (_, fexp, _) -> append vids (functions fexp)
                  | Some _, _ -> acc
                ) acc edges
            ) (Some []) (FileCfg.Cfg.next u)
          |> Option.map (fun vids -> List.sort_uniq compare (List.filter (Hashtbl.mem defined) vids))
        in
        (* The call graph of the defined functions, from the call edges of their live nodes, and the call nodes of each
           function. A node that may call any function cannot call one that is not used as a value. *)
        let calls = Hashtbl.create 113 in
        let calls_any = Hashtbl.create 17 in
        let call_sites = Hashtbl.create 113 in
        NH.iter (fun u _ ->
            let caller = (Node.find_fundec u).svar.vid in
            match callees u with
            | None -> Hashtbl.replace calls_any caller ()
            | Some vids -> List.iter (fun vid -> Hashtbl.add calls caller vid; Hashtbl.add call_sites vid u) vids
          ) (Lazy.force node_contexts);
        (* The defined functions that calls of some functions may lead to, including them, or None if any. *)
        let reached_from vids =
          let seen = Hashtbl.create 17 in
          let any = ref false in
          let rec visit vid =
            if not (Hashtbl.mem seen vid) then (
              Hashtbl.replace seen vid ();
              if Hashtbl.mem calls_any vid then any := true;
              List.iter visit (Hashtbl.find_all calls vid)
            )
          in
          List.iter visit vids;
          if !any then None else Some (Hashtbl.fold (fun vid () acc -> vid :: acc) seen [])
        in
        (* The functions that the file uses as values rather than only calling them directly. *)
        let used = Hashtbl.create 17 in
        Cil.visitCilFileSameGlobals (object (self)
            inherit Cil.nopCilVisitor
            method! vinst = function
              | Call (lval, Lval (Var _, NoOffset), args, _, _) ->
                Option.iter (fun lval -> ignore (Cil.visitCilLval (self :> Cil.cilVisitor) lval)) lval;
                List.iter (fun arg -> ignore (Cil.visitCilExpr (self :> Cil.cilVisitor) arg)) args;
                SkipChildren
              | _ -> DoChildren
            method! vvrbl v =
              if Cil.isFunctionType v.vtype then Hashtbl.replace used v.vid ();
              SkipChildren
          end) !Cilfacade.current_file;
        let calls_setjmp (fundec: fundec) =
          let setjmp = ref false in
          let visitor = object
            inherit Cil.nopCilVisitor
            method! vinst = function
              | Call (_, Lval (Var f, NoOffset), args, _, _) ->
                begin match (LibraryFunctions.find ~nowarn:true f).special args with
                  | Setjmp _ -> setjmp := true
                  | _ -> ()
                  | exception _ -> setjmp := true
                end;
                SkipChildren
              | _ -> SkipChildren
          end
          in
          ignore (Cil.visitCilFunction visitor fundec);
          !setjmp
        in
        (* The functions that main calls once, by vid, with the path of calls from main to them: the function and
           nodes of each call. A function may be called at several nodes of the same function, if each call excludes the
           others. *)
        let once = Hashtbl.create 17 in
        let queue = Queue.create () in
        if not (Hashtbl.mem used main_fundec.svar.vid) && Hashtbl.find_all call_sites main_fundec.svar.vid = [] && not (calls_setjmp main_fundec) then (
          Hashtbl.replace once main_fundec.svar.vid (main_fundec, []);
          Queue.add main_fundec queue
        );
        while not (Queue.is_empty queue) do
          let g = Queue.pop queue in
          let path = snd (Hashtbl.find once g.svar.vid) in
          let direct = List.filter_map (fun u ->
              match FileCfg.Cfg.next u with
              | [([(_, Proc (_, Lval (Var f, NoOffset), _))], _)] when Hashtbl.mem defined f.vid && not (Hashtbl.mem once f.vid) -> Some (f, u)
              | _ -> None
            ) (nodes_of g)
          in
          List.iter (fun (f: varinfo) ->
              let cs = List.filter_map (fun (f', u) -> if CilType.Varinfo.equal f f' then Some u else None) direct in
              let fundec = Hashtbl.find defined f.vid in
              if List.compare_lengths (Hashtbl.find_all call_sites f.vid) cs = 0 && not (Hashtbl.mem used f.vid)
                 && (f.vstorage = Static || not !uses_other_files)
                 && List.for_all (fun u -> let after = reachable (List.map snd (successors u)) in List.for_all (fun u' -> not (NH.mem after u')) cs) cs
                 && not (calls_setjmp fundec) then (
                Hashtbl.replace once f.vid (fundec, path @ [(g, cs)]);
                Queue.add fundec queue
              )
            ) (List.sort_uniq CilType.Varinfo.compare (List.map fst direct))
        done;
        let once_functions = Hashtbl.fold (fun _ (fundec, _) acc -> fundec :: acc) once [] in
        let once_functions = List.sort (fun (a: fundec) (b: fundec) -> compare (List.length (snd (Hashtbl.find once a.svar.vid)), a.svar.vname) (List.length (snd (Hashtbl.find once b.svar.vid)), b.svar.vname)) once_functions in
        (* The call nodes in each function that main calls once whose calls may lead to each defined function. *)
        let inside = Hashtbl.create 113 in
        List.iter (fun (g: fundec) ->
            List.iter (fun u ->
                let reached = match callees u with
                  | None -> None
                  | Some [] -> Some []
                  | Some vids -> reached_from vids
                in
                let reached = match reached with
                  | Some vids -> vids
                  | None -> Hashtbl.fold (fun vid _ acc -> vid :: acc) defined []
                in
                List.iter (fun vid -> Hashtbl.add inside vid (g.svar.vid, u)) reached
              ) (nodes_of g)
          ) once_functions;
        (* The predecessors of the nodes of these functions by feasible edges. *)
        let preds = NH.create 64 in
        List.iter (fun g -> List.iter (fun u -> List.iter (fun (_, v) -> NH.add preds v u) (successors u)) (nodes_of g)) once_functions;
        (* The nodes on whose outgoing edges an access at a node may be made: in these functions, only those with a
           feasible edge to it, which excludes, e.g., the back edge of a do-while(0) loop, if there are any. *)
        let accessing v all_preds =
          if Hashtbl.mem once (Node.find_fundec v).svar.vid then match NH.find_all preds v with [] -> all_preds | preds -> preds
          else all_preds
        in
        (* The positions of an access of main at a node, or None if it has none in main. An access at the entry of main
           is before every point. *)
        let positions v preds =
          let fundec = Node.find_fundec v in
          let own = if Hashtbl.mem once fundec.svar.vid then List.map (fun u -> (fundec.svar.vid, u, `Edge)) preds else [] in
          let positions = own @ List.map (fun (vid, u) -> (vid, u, `Inside)) (Hashtbl.find_all inside fundec.svar.vid) in
          if List.exists (fun (vid, _, _) -> vid = main_fundec.svar.vid) positions then Some positions
          else match v with
            | Node.FunctionEntry fd when CilType.Fundec.equal fd main_fundec -> Some []
            | _ -> None
        in
        let is_main_tid = function
          | `Lifted tid -> ThreadIdDomain.Thread.is_main tid
          | _ -> false
        in
        (* The accesses to each global, by vid, and those through unknown pointers. Each one has the locks held, the
           MHP information of the threads that make it, and if it is main's, its positions. *)
        let located = Hashtbl.create 113 in
        let unknown = ref [] in
        NH.iter (fun v (events, preds) ->
            match events with
            | `Top -> () (* not events_known *)
            | `Lifted _ ->
              let preds = accessing v preds in
              let mhps = List.sort_uniq MHP.compare (List.concat_map mhps_at (v :: preds)) in
              let only_main = mhps <> [] && List.for_all (fun (mhp: MHP.t) -> is_main_tid mhp.tid) mhps in
              (* The positions of an access, from the edges entering the node that may make it, if there are any. *)
              let main_positions = Hashtbl.create 3 in
              let main_positions var_opt =
                let key = Option.map (fun (v: varinfo) -> v.vid) var_opt in
                match Hashtbl.find_opt main_positions key with
                | Some x -> x
                | None ->
                  let making = List.filter (fun u ->
                      List.exists (fun (edges, v') -> Node.equal v v' && List.exists (fun (_, edge) -> Concurrency.edge_may_access var_opt edge) edges) (FileCfg.Cfg.next u)
                    ) preds
                  in
                  let x = positions v (if making = [] then preds else making) in
                  Hashtbl.replace main_positions key x;
                  x
              in
              let main_mhps = List.filter (fun (mhp: MHP.t) -> is_main_tid mhp.tid) mhps in
              let seen = ref [] in (* to skip duplicates at this node *)
              AccessDomain.EventSet.iter (fun ({var_opt; offs_opt; multi; _} as event: AccessDomain.Event.t) ->
                  if is_access event then (
                    let locks = access_locks event in
                    let is_main = not multi || only_main in
                    let target = Option.map (fun (global: varinfo) ->
                        let global = object_of global in
                        (global.vid, BatOption.map_default (Concurrency.Region.accessed_fields global) [] offs_opt)
                      ) var_opt
                    in
                    let same (target', is_main', locks') =
                      Option.equal (fun (vid, fields) (vid', fields') -> vid = vid' && List.equal Concurrency.Region.equal_step fields fields') target target'
                      && Bool.equal is_main is_main' && LockDomain.MustLockset.equal locks locks'
                    in
                    if not (List.exists same !seen) then (
                      seen := (target, is_main, locks) :: !seen;
                      let access =
                        if is_main then {held = locks; main_positions = main_positions var_opt; mhps = main_mhps}
                        else {held = locks; main_positions = None; mhps}
                      in
                      match target with
                      | Some (vid, fields) -> Hashtbl.add located vid (fields, access)
                      | None -> unknown := access :: !unknown
                    )
                  )
                ) events
          ) node_events;
        let accesses_to (global: varinfo) =
          Hashtbl.find_all located global.vid
          @ List.concat_map (fun fields -> List.map (fun access -> (fields, access)) !unknown) (may_point_to global)
        in
        (* Cached reachability and dominance in the functions that main calls once. *)
        let cached table key compute =
          match NH.find_opt table key with
          | Some x -> x
          | None -> let x = compute () in NH.replace table key x; x
        in
        let reached_nodes = NH.create 64 in
        let reach n = cached reached_nodes n (fun () -> reachable [n]) in
        let entry_of (g: fundec) = Node.FunctionEntry g in
        let all_reached = Hashtbl.create 17 in
        let reached_in (g: fundec) =
          match Hashtbl.find_opt all_reached g.svar.vid with
          | Some n -> n
          | None -> let n = NH.length (reach (entry_of g)) in Hashtbl.replace all_reached g.svar.vid n; n
        in
        (* The nodes of a marker's function that are reached from its entry on paths that avoid the marker. *)
        let avoiding_before = NH.create 64 in
        let avoiding_after = NH.create 64 in
        let avoiding m =
          let avoid n = if m.m_after then on_line m.m_line n else Node.equal n m.m_entry in
          cached (if m.m_after then avoiding_after else avoiding_before) m.m_entry (fun () -> reachable ~avoid [entry_of m.m_fundec])
        in
        (* Whether every path to a node of the marker's function passes the marker, and how many nodes it dominates. *)
        let dominates m n = not (NH.mem (avoiding m) n) && not (m.m_after && on_line m.m_line n) in
        let dominated_count m = reached_in m.m_fundec - NH.length (avoiding m) in
        let call_dominated = NH.create 17 in
        let call_dominated_count (g: fundec) c =
          cached call_dominated c (fun () -> reached_in g - NH.length (reachable ~avoid:(Node.equal c) [entry_of g]))
        in
        (* Whether the edges leaving a node may be taken after the marker. *)
        let after m n = NH.mem (reach m.m_start) n in
        let path_of m = snd (Hashtbl.find once m.m_fundec.svar.vid) in
        (* Whether every path from an entry marker to the return of its function passes the exit marker. *)
        let returns = Hashtbl.create 17 in
        let exits_on_return b z =
          let key = (b.m_entry, b.m_after, z.m_entry, z.m_after) in
          match Hashtbl.find_opt returns key with
          | Some x -> x
          | None ->
            let avoid n = if z.m_after then on_line z.m_line n else Node.equal n z.m_entry in
            let x = not (NH.mem (reachable ~avoid [b.m_start]) (Node.Function b.m_fundec)) in
            Hashtbl.replace returns key x;
            x
        in
        (* Whether an access at some positions is outside the window of an epoch. *)
        let outside b z positions =
          let path = path_of b in
          List.for_all (fun (vid, s, kind) ->
              if vid = b.m_fundec.svar.vid then
                not (after b s) || (match z with Some z -> dominates z s | None -> false)
              else
                match List.find_opt (fun ((g: fundec), _) -> g.svar.vid = vid) path with
                | Some (_, cs) ->
                  (kind = `Inside && List.exists (Node.equal s) cs) (* located in the called function *)
                  || not (List.exists (fun c -> NH.mem (reach c) s) cs)
                  || (match z with Some z -> exits_on_return b z | None -> false)
                | None -> true (* in a function off the chain, located by its call on the chain *)
            ) positions
        in
        (* The markers in a function that main calls once, visited at most once per call: before the statement at a
           line, or after it if the line consists of instructions and all edges leaving it target one node that is not
           a marker, e.g., because it is a loop head. *)
        let markers_of = Hashtbl.create 17 in
        let markers (g: fundec) =
          match Hashtbl.find_opt markers_of g.svar.vid with
          | Some ms -> ms
          | None ->
            let nodes = nodes_of g in
            let lines = List.sort_uniq compare (List.filter_map line_of nodes) in
            let befores = List.filter_map (fun line ->
                Option.bind (marker g line) (fun (loc, b) ->
                    let again = NH.fold (fun u () again ->
                        again || (not (on_line line u) && List.exists (fun (_, v) -> Node.equal v b) (successors u))
                      ) (reach b) false
                    in
                    if again then None else Some {m_loc = loc; m_after = false; m_fundec = g; m_line = line; m_entry = b; m_start = b}
                  )
              ) lines
            in
            let ms = List.concat_map (fun m ->
                let line_nodes = List.filter (on_line m.m_line) nodes in
                let exits = List.concat_map (fun u -> List.filter_map (fun (_, v) -> if on_line m.m_line v then None else Some v) (successors u)) line_nodes in
                let instructions = List.for_all (function Node.Statement {skind = Instr _; _} -> true | _ -> false) line_nodes in
                match exits with
                | v :: rest when instructions && List.for_all (Node.equal v) rest && not (List.exists (fun m' -> Node.equal m'.m_entry v) befores) ->
                  [m; {m with m_after = true; m_start = v}]
                | _ -> [m]
              ) befores
            in
            Hashtbl.replace markers_of g.svar.vid ms;
            ms
        in
        (* Earlier markers first: by the number of nodes dominated at each level of their call chains, and before the
           statement at a line, the call there, and after it. *)
        let earliness m =
          List.map (fun ((g: fundec), cs) -> (List.fold_left (fun d c -> max d (call_dominated_count g c)) 0 cs, 1)) (path_of m) @ [(dominated_count m, if m.m_after then 2 else 0)]
        in
        let rec compare_earliness k1 k2 =
          match k1, k2 with
          | (d1, r1) :: k1, (d2, r2) :: k2 -> if d1 <> d2 then compare d2 d1 else if r1 <> r2 then compare r1 r2 else compare_earliness k1 k2
          | _ -> compare (List.length k1) (List.length k2)
        in
        (* Whether another thread that accesses a global may run at a node of main or after a call leaving it, which
           includes the creation of the first such thread. *)
        let other_mhps = lazy (
          let mhps = Hashtbl.fold (fun _ (_, (access: located_access)) acc -> if access.main_positions = None then access.mhps @ acc else acc) located [] in
          let mhps = List.fold_left (fun acc (access: located_access) -> if access.main_positions = None then access.mhps @ acc else acc) mhps !unknown in
          List.sort_uniq MHP.compare (List.filter (fun (mhp: MHP.t) -> not (is_main_tid mhp.tid)) mhps)
        )
        in
        let parallel_nodes = NH.create 64 in
        let parallel n =
          cached parallel_nodes n (fun () ->
              List.exists (fun at -> List.exists (MHP.may_happen_in_parallel at) (Lazy.force other_mhps)) (mhps_at n)
            )
        in
        let concurrent n =
          parallel n
          || List.exists (fun (edges, v) -> List.exists (function (_, Edge.Proc _) -> true | _ -> false) edges && parallel v) (successors n)
        in
        (* The number of nodes of the functions that main calls once in a window, and of those at which another thread
           may run: a node of a call counts the nodes of the called function, too. A call of other functions counts
           the nodes of all functions it may lead to, which are not called once, if another thread may run at it. *)
        let called = NH.create 17 in
        Hashtbl.iter (fun _ (fundec, path) -> match List.rev path with (_, cs) :: _ -> List.iter (fun c -> NH.add called c fundec) cs | [] -> ()) once;
        let reached_counts = NH.create 64 in
        let reached_count n =
          cached reached_counts n (fun () ->
              match Option.bind (callees n) (fun vids -> reached_from (List.filter (fun vid -> not (Hashtbl.mem once vid)) vids)) with
              | Some vids -> List.fold_left (fun count vid -> count + List.length (nodes_of (Hashtbl.find defined vid))) 0 vids
              | None -> 0
            )
        in
        let totals = Hashtbl.create 17 in
        let rec weight n =
          let own = 1 + reached_count n in
          List.fold_left (fun (w, c) f -> let (w', c') = total f in (w + w', c + c')) (own, if concurrent n then own else 0) (NH.find_all called n)
        and total (f: fundec) =
          match Hashtbl.find_opt totals f.svar.vid with
          | Some w -> w
          | None ->
            let w = List.fold_left (fun (w, c) n -> let (w', c') = weight n in (w + w', c + c')) (0, 0) (nodes_of f) in
            Hashtbl.replace totals f.svar.vid w;
            w
        in
        (* The nodes of the functions on the call chain of a window in it, which includes the nodes of calls in it. With
           an exit, the nodes after the calls on the chain do not count: they are in the window only on paths that skip
           the exit, e.g., the failure paths of an initialization, which should make a window neither larger nor
           meaningful. *)
        let window_nodes b z =
          let nodes = NH.create 64 in
          NH.iter (fun n () -> if not (match z with Some z -> dominates z n | None -> false) then NH.replace nodes n ()) (reach b.m_start);
          if z = None then
            List.iter (fun (_, cs) -> List.iter (fun c -> NH.iter (fun n () -> NH.replace nodes n ()) (reachable (List.map snd (successors c)))) cs) (path_of b);
          nodes
        in
        let size nodes = NH.fold (fun n () (w, c) -> let (w', c') = weight n in (w + w', c + c')) nodes (0, 0) in
        (* Whether a window may contain accesses of other threads: one of them may run at its entry, or may be created in
           it, i.e., the creation of the thread or of an ancestor is at a node in it or in a function that a call there
           may lead to. *)
        let meaningful b nodes (others: located_access list) =
          let functions = lazy (
            NH.fold (fun u () acc ->
                match acc, callees u with
                | None, _ | _, None -> None
                | Some vids, Some vids' -> Option.map (fun r -> r @ vids) (reached_from vids')
              ) nodes (Some [])
          )
          in
          let in_window n =
            NH.mem nodes n || match Lazy.force functions with
            | None -> true
            | Some vids -> List.mem (Node.find_fundec n).svar.vid vids
          in
          List.exists (fun (other: located_access) ->
              List.exists (fun (mhp: MHP.t) ->
                  List.exists (fun at_entry -> MHP.may_happen_in_parallel at_entry mhp) (mhps_at b.m_start)
                  || match mhp.tid with
                  | `Lifted tid ->
                    begin match ThreadIdDomain.Thread.creations tid with
                      | Some creations -> List.exists (function (_, Some (n, _)) -> in_window n | (_, None) -> false) creations
                      | None -> true
                    end
                  | _ -> true
                ) other.mhps
            ) others
        in
        (* The best window outside which main makes some accesses: the one with the most nodes at which other threads may
           run, and of those the smallest one, so that windows that only differ by main's single-threaded code are the
           same, e.g., with the entry right before the first thread creation. *)
        let window (accesses: located_access list) others =
          let positions = List.map (fun (a: located_access) -> Option.get a.main_positions) accesses in
          let candidates = List.concat_map (fun g ->
              let ms = markers g in
              let latest_first = List.sort (fun z1 z2 -> compare (dominated_count z1, not z1.m_after) (dominated_count z2, not z2.m_after)) ms in
              List.filter_map (fun b ->
                  if List.for_all (outside b None) positions then Some (b, None)
                  else
                    List.find_map (fun z ->
                        if z.m_line <> b.m_line && dominates b z.m_entry && List.for_all (outside b (Some z)) positions then Some (b, Some z)
                        else None
                      ) latest_first
                ) ms
            ) once_functions
          in
          let better ((b, _), (s, c)) ((b', _), (s', c')) =
            c > c' || (c = c' && (s < s' || (s = s' && compare_earliness (earliness b) (earliness b') < 0)))
          in
          List.fold_left (fun best ((b, z) as w) ->
              let nodes = window_nodes b z in
              if not (meaningful b nodes others) then best
              else
                let candidate = (w, size nodes) in
                match best with
                | Some best when not (better candidate best) -> Some best
                | _ -> Some candidate
            ) None candidates
          |> Option.map fst
        in
        let same_marker m m' = Node.equal m.m_entry m'.m_entry && Bool.equal m.m_after m'.m_after in
        let same_window (b, z) (b', z') = same_marker b b' && Option.equal same_marker z z' in
        let facts = List.concat_map (fun global ->
            Concurrency.fold_regions global (accesses_to global) (fun region accesses ->
                let accesses = List.map snd accesses in
                let others = List.filter (fun (access: located_access) -> access.main_positions = None) accesses in
                let held = List.fold_left (fun acc (access: located_access) ->
                    LockDomain.MustLockset.join acc access.held (* join of must set is intersection *)
                  ) (LockDomain.MustLockset.all ()) others
                in
                let locks =
                  if others = [] || LockDomain.MustLockset.is_all held then [] (* only main accesses it *)
                  else Concurrency.exportable_locks region (LockDomain.MustLockset.elements held)
                in
                List.fold_left (fun (facts, whole) (must_lock, lock) ->
                    let without = List.filter (fun (access: located_access) -> not (LockDomain.MustLockset.mem must_lock access.held)) accesses in
                    if without = [] then (facts, true)
                    else if List.exists (fun (access: located_access) -> access.main_positions = None) without then (facts, whole)
                    else
                      match window without others with
                      | Some w -> (((region, lock), w) :: facts, whole)
                      | None -> (facts, whole)
                  ) ([], false) locks
              )
          ) (Concurrency.objects ())
        in
        (* Prefer whole, then shared, and do not repeat a fact for a part of a region in the same epoch. *)
        let facts = List.filter (fun ((((global, fields) as region), lock), w) ->
            not (covers protected region lock || covers shared_protected region lock)
            && not (List.exists (fun (((global', fields'), lock'), w') ->
                same_window w w' && CilType.Varinfo.equal global global' && List.compare_lengths fields' fields < 0
                && Concurrency.Region.is_prefix fields' fields && String.equal (Concurrency.Lock.name lock) (Concurrency.Lock.name lock')
              ) facts)
          ) facts
        in
        (* One epoch per distinct window, earliest entry first. *)
        let windows = List.fold_left (fun ws (_, w) -> if List.exists (same_window w) ws then ws else w :: ws) [] facts in
        let windows = List.sort (fun (b, z) (b', z') ->
            match compare_earliness (earliness b) (earliness b') with
            | 0 -> compare (Option.map (fun z -> (dominated_count z, not z.m_after)) z') (Option.map (fun z -> (dominated_count z, not z.m_after)) z)
            | c -> c
          ) windows
        in
        let marker_point m = point ~after:m.m_after ~thread:"main" m.m_loc [m.m_entry] in
        let marker_name m = Printf.sprintf "%s%d_%d" (if m.m_after then "after_" else "") m.m_loc.line m.m_loc.column in
        List.map (fun ((b, z) as w) ->
            let protected = List.filter_map (fun (fact, w') -> if same_window w w' then Some fact else None) facts in
            let exit = match z with
              | Some z -> [("exit", `String (marker_point z))]
              | None -> []
            in
            let epoch = `O ([
                ("kind", `String "interval"); ("thread", `String "main");
                ("entry", `String (marker_point b));
              ] @ exit @ [("bindings", `A [])])
            in
            let name = "initialized_" ^ marker_name b ^ BatOption.map_default (fun z -> "_until_" ^ marker_name z) "" z in
            (name, epoch, protected)
          ) windows
      | _ -> []
    in

    let epochs, scoped = match shared with
      | Some (epoch, protected) -> [("shared", epoch)], List.map (fun fact -> (fact, "shared")) protected
      | None -> [], []
    in
    let epochs = epochs @ List.map (fun (name, epoch, _) -> (name, epoch)) initialized in
    let scoped = scoped @ List.concat_map (fun (name, _, protected) -> List.map (fun fact -> (fact, name)) protected) initialized in
    let protected = List.map (fun fact -> (fact, "whole")) protected @ scoped in
    let sorted table = List.sort (fun (a, _) (b, _) -> String.compare a b) (Hashtbl.fold (fun id value xs -> (id, value) :: xs) table []) in
    (sorted thread_fields, sorted point_fields, accesses, thread_facts, epochs, protected)

  let write () =
    let input_files = GobConfig.get_string_list "files" in
    let data_model = match GobConfig.get_string "exp.architecture" with
      | "64bit" -> "LP64"
      | "32bit" -> "ILP32"
      | _ -> failwith "invalid architecture"
    in
    let specification = Option.map (fun (module Task: Svcomp.Task) ->
        Svcomp.Specification.to_string Task.specification
      ) !Svcomp.task
    in
    let specification =
      match specification with
      | None when entry_type_enabled Concurrency.entry_type ->
        Some "CHECK( init(main()), LTL(G ! data-race) )"
      | specification -> specification
    in
    let task = Entry.task ~input_files ~data_model ~specification in

    let local_lvals n local =
      if GobConfig.get_bool "witness.invariant.accessed" then (
        match R.ask_local_node n ~local MayAccessed with
        | `Top ->
          Lval.Set.top ()
        | (`Lifted _) as es ->
          let lvals = AccessDomain.EventSet.fold (fun e lvals ->
              match e with
              | {var_opt = Some var; offs_opt = Some offs; kind = Write; _} ->
                Lval.Set.add (Var var, offs) lvals
              | _ ->
                lvals
            ) es (Lval.Set.empty ())
          in
          let lvals =
            FileCfg.Cfg.next n
            |> List.to_seq
            |> Seq.filter_map (fun (_, next_n) ->
                match R.ask_local_node next_n MayAccessed with
                | `Top -> None
                | `Lifted _ as es -> Some es)
            |> Seq.fold_left AccessDomain.EventSet.union (AccessDomain.EventSet.empty ())
            |> fun es -> AccessDomain.EventSet.fold (fun e lvals ->
                match e with
                | {var_opt = Some var; offs_opt = Some offs; kind = Read; _} ->
                  Lval.Set.add (Var var, offs) lvals
                | _ ->
                  lvals
              ) es lvals
          in
          lvals
      )
      else
        Lval.Set.top ()
    in

    let entries = [] in

    let cnt_loop_invariant = ref 0 in
    let cnt_location_invariant = ref 0 in
    let cnt_flow_insensitive_invariant = ref 0 in
    let cnt_loop_transition_invariant = ref 0 in

    let invariant_global_nodes = lazy (R.ask_global InvariantGlobalNodes) in

    let fold_flow_insensitive_as_location ~inv f acc =
      (* Currently same invariants (from InvariantGlobal query) for all nodes (from InvariantGlobalNodes query).
         The alternative would be querying InvariantGlobal per local unknown when looping over them to generate location invariants.
         See: https://github.com/goblint/analyzer/pull/1394#discussion_r1698149514. *)
      let invs = Invariant.Exp.process inv in
      Queries.NS.fold (fun n acc ->
          let fundec = Node.find_fundec n in
          match WitnessInvariant.location_location n with (* Not just using Node.location because it returns expression location which may be invalid for location invariant (e.g. inside conditional). *)
          | Some loc ->
            let location_function = fundec.svar.vname in
            let location = Entry.location ~location:loc ~location_function in
            List.fold_left (fun acc inv ->
                f ~location ~inv acc
              ) acc invs
          | None -> acc
        ) (Lazy.force invariant_global_nodes) acc
    in

    let invariant_vars = ref (Queries.VS.empty ()) in (* TODO: dirty imperative hack *)
    let add_invariant_vars (inv: Invariant.Exp.t): unit =
      let inv_vars = Queries.VS.of_list (Basetype.CilExp.get_vars (Invariant.Exp.to_cil inv)) in (* TODO: to_cil breaks abstraction *)
      invariant_vars := Queries.VS.union !invariant_vars inv_vars
    in

    (* Generate invariant set *)
    let entries =
      if entry_type_enabled YamlWitnessType.InvariantSet.entry_type then (
        let invariants = [] in

        (* Generate location invariants *)
        let invariants =
          if invariant_type_enabled YamlWitnessType.InvariantSet.LocationInvariant.invariant_type then (
            LH.fold (fun loc ns acc ->
                let inv = List.fold_left (fun acc n ->
                    let local = R.local_node n in
                    let lvals = local_lvals n local in
                    Invariant.(acc || R.ask_local_node n ~local (Invariant {Invariant.default_context with lvals})) [@coverage off] (* bisect_ppx cannot handle redefined (||) *)
                  ) (Invariant.bot ()) ns
                in
                match inv with
                | `Lifted inv ->
                  let fundec = Node.find_fundec (List.hd ns) in (* TODO: fix location hack *)
                  let location_function = fundec.svar.vname in
                  let location = Entry.location ~location:loc ~location_function in
                  let invs = Invariant.Exp.process inv in
                  List.fold_left (fun acc inv ->
                      add_invariant_vars inv;
                      let invariant = Invariant.Exp.show inv in
                      let invariant = Entry.location_invariant ~location ~invariant in
                      incr cnt_location_invariant;
                      invariant :: acc
                    ) acc invs
                | `Bot | `Top -> (* TODO: 0 for bot (dead code)? *)
                  acc
              ) (Lazy.force location_nodes) invariants
          )
          else
            invariants
        in

        (* Generate loop invariants *)
        let invariants =
          if invariant_type_enabled YamlWitnessType.InvariantSet.LoopInvariant.invariant_type then (
            LH.fold (fun loc ns acc ->
                if WitnessInvariant.emit_loop_head then ( (* TODO: remove double condition? *)
                  let inv = List.fold_left (fun acc n ->
                      let local = R.local_node n in
                      Invariant.(acc || R.ask_local_node n ~local (Invariant Invariant.default_context)) [@coverage off] (* bisect_ppx cannot handle redefined (||) *)
                    ) (Invariant.bot ()) ns
                  in
                  match inv with
                  | `Lifted inv ->
                    let fundec = Node.find_fundec (List.hd ns) in (* TODO: fix location hack *)
                    let location_function = fundec.svar.vname in
                    let location = Entry.location ~location:loc ~location_function in
                    let invs = Invariant.Exp.process inv in
                    List.fold_left (fun acc inv ->
                        add_invariant_vars inv;
                        let invariant = Invariant.Exp.show inv in
                        let invariant = Entry.loop_invariant ~location ~invariant in
                        incr cnt_loop_invariant;
                        invariant :: acc
                      ) acc invs
                  | `Bot | `Top -> (* TODO: 0 for bot (dead code)? *)
                    acc
                )
                else
                  acc
              ) (Lazy.force loop_nodes) invariants
          )
          else
            invariants
        in

        (* Generate loop transition invariants *)
        let invariants =
          if entry_type_enabled YamlWitnessType.InvariantSet.entry_type && invariant_type_enabled YamlWitnessType.InvariantSet.LoopTransitionInvariant.invariant_type then (
            LH.fold (fun loc ns acc ->
                if WitnessInvariant.emit_loop_head then ( (* TODO: remove double condition? *)
                  (* Join over all (unrolled) nodes at a location to generate a sound transition invariant.
                     Required because transitions can (and do) go from one unrolled node to another and
                     just disjuncting their transition invariants doesn't account for transitions between them. *)
                  let local = List.fold_left (fun acc n ->
                      let local = R.local_node n in
                      Spec.D.join acc local
                    ) (Spec.D.bot ()) ns
                  in
                  let inv = R.ask_local_node (List.hd ns) ~local (InvariantTransition Invariant.default_context) in (* TODO: fix node hack *)
                  match inv with
                  | `Lifted inv ->
                    let fundec = Node.find_fundec (List.hd ns) in (* TODO: fix location hack *)
                    let location_function = fundec.svar.vname in
                    let location = Entry.location ~location:loc ~location_function in
                    let invs = Invariant.Exp.process inv in
                    List.fold_left (fun acc inv ->
                        add_invariant_vars inv;
                        let invariant = Invariant.Exp.show inv in
                        let invariant = Entry.loop_transition_invariant ~location ~invariant in
                        incr cnt_loop_transition_invariant;
                        invariant :: acc
                      ) acc invs
                  | `Bot | `Top -> (* TODO: 0 for bot (dead code)? *)
                    acc
                )
                else
                  acc
              ) (Lazy.force loop_nodes) invariants
          )
          else
            invariants
        in

        (* Generate flow-insensitive invariants *)
        let invariants =
          if invariant_type_enabled YamlWitnessType.InvariantSet.FlowInsensitiveInvariant.invariant_type then (
            GHT.fold (fun g v acc ->
                match g with
                | `Left g -> (* global unknown from analysis Spec *)
                  begin match R.ask_global (InvariantGlobal (Obj.repr g)), GobConfig.get_string "witness.invariant.flow_insensitive-as" with
                    | `Lifted inv, "invariant_set-flow_insensitive_invariant" ->
                      let invs = Invariant.Exp.process inv in
                      List.fold_left (fun acc inv ->
                          add_invariant_vars inv;
                          let invariant = Invariant.Exp.show inv in
                          let invariant = Entry.flow_insensitive_invariant ~invariant in
                          incr cnt_flow_insensitive_invariant;
                          invariant :: acc
                        ) acc invs
                    | `Lifted inv, "invariant_set-location_invariant" ->
                      (* TODO: fold_flow_insensitive_as_location is now only used here, inline/move? *)
                      fold_flow_insensitive_as_location ~inv (fun ~location ~inv acc ->
                          add_invariant_vars inv;
                          let invariant = Invariant.Exp.show inv in
                          let invariant = Entry.location_invariant ~location ~invariant in
                          incr cnt_location_invariant;
                          invariant :: acc
                        ) acc
                    | `Lifted _, _
                    | `Bot, _ | `Top, _ -> (* global bot might only be possible for alloc variables, if at all, so emit nothing *)
                      acc
                  end
                | `Right _ -> (* global unknown for FromSpec contexts *)
                  acc
              ) gh invariants
          )
          else
            invariants
        in

        let invariants = List.rev invariants in
        let entry = Entry.invariant_set ~task ~invariants in
        entry :: entries
      )
      else
        entries
    in

    (* Generate flow-insensitive entries (ghost instrumentation) *)
    let entries =
      if entry_type_enabled YamlWitnessType.GhostInstrumentation.entry_type then (
        (* TODO: only at most one ghost_instrumentation entry can ever be produced, so this fold and deduplication is overkill *)
        let module EntrySet = Queries.YS in
        fst @@ GHT.fold (fun g v accs ->
            match g with
            | `Left g -> (* global unknown from analysis Spec *)
              begin match R.ask_global (YamlEntryGlobal (Obj.repr g, task, !invariant_vars)) with
                | `Lifted _ as inv ->
                  Queries.YS.fold (fun entry (acc, acc') ->
                      if EntrySet.mem entry acc' then (* deduplicate only with other global entries because local ones have different locations anyway *)
                        accs
                      else
                        (acc @ [entry], EntrySet.add entry acc') (* TODO: appending entry is inefficient, but currently there's only ever at most one *)
                    ) inv accs
                | `Top ->
                  accs
              end
            | `Right _ -> (* global unknown for FromSpec contexts *)
              accs
          ) gh (entries, EntrySet.empty ())
      )
      else
        entries
    in

    let common_format_version =
      List.to_seq entries
      |> Seq.map (fun (e: YamlWitnessType.Entry.t) -> YamlWitnessVersion.of_string e.metadata.format_version) (* TODO: avoid back and forth string conversion *)
      |> Seq.fold_left (fun acc v -> Some (BatOption.map_default (YamlWitnessVersion.join v) v acc)) None
      |> Option.map YamlWitnessVersion.show
    in
    let common_format_version =
      if entry_type_enabled Concurrency.entry_type then Some "2.1" else common_format_version
    in
    let entries =
      match common_format_version with
      | Some common_format_version ->
        List.map (fun (e: YamlWitnessType.Entry.t) ->
            {e with metadata = {e.metadata with format_version = common_format_version}}
          ) entries
      | None -> entries
    in

    let yaml_entries = List.rev_map YamlWitnessType.Entry.to_yaml entries in (* reverse to make entries in file in the same order as generation messages *)
    let yaml_entries =
      if entry_type_enabled Concurrency.entry_type then
        let threads, points, accesses, thread_facts, epochs, protected = concurrency_details () in
        (* No fact accounts for the effects of a call that the analysis ignored: the callee may access, lock, create or
           join anything. *)
        let accesses, thread_facts, epochs, protected =
          if !AnalysisState.call_ignored then (
            M.warn_noloc ~category:Witness "no concurrency facts exported: the analysis ignored a call of an unknown function, or of a library function with the wrong number of arguments (withheld: %d protects, %d accesses, %d thread facts)" (List.length protected) (List.length accesses) (List.length thread_facts);
            [], [], [], []
          )
          else
            accesses, thread_facts, epochs, protected
        in
        yaml_entries @ [Concurrency.entry ~task ~threads ~points ~accesses ~thread_facts ~epochs ~protected]
      else
        yaml_entries
    in

    M.msg_group Info ~category:Witness "witness generation summary" [
      (Pretty.dprintf "location invariants: %d" !cnt_location_invariant, None);
      (Pretty.dprintf "loop invariants: %d" !cnt_loop_invariant, None);
      (Pretty.dprintf "flow-insensitive invariants: %d" !cnt_flow_insensitive_invariant, None);
      (Pretty.dprintf "loop transition invariants: %d" !cnt_loop_transition_invariant, None);
      (Pretty.dprintf "total generation entries: %d" (List.length yaml_entries), None);
    ];

    yaml_entries_to_file yaml_entries (Fpath.v (GobConfig.get_string "witness.yaml.path"))

  let write () =
    Timing.wrap "yaml witness" write ()

  let write ~svcomp_result =
    if GobConfig.get_bool "witness.yaml.sv-comp-true-only" then (
      match svcomp_result with
      | Some (Ok Svcomp.Result.True) -> write ()
      | _ -> ()
    )
    else
      write ()
end

let init () =
  match GobConfig.get_string "witness.yaml.validate" with
  | "" -> ()
  | path ->
    (* Check witness existence before doing the analysis. *)
    if not (Sys.file_exists path) then (
      Logs.error "witness.yaml.validate: %s not found" path;
      Svcomp.errorwith "witness missing"
    )

let loc_of_location ~file_hashes ~input_file_hashes (location: YamlWitnessType.Location.t): Cil.location =
  let file =
    match WitnessUtil.FileHashes.find_file_hash input_file_hashes location.file_name with
    | Some input_file_hash ->
      begin match WitnessUtil.FileHashes.find_file_hash file_hashes location.file_name, WitnessUtil.FileHashes.find_hash_file file_hashes input_file_hash with
        | Some file_hash, None -> (* original file exists but mapping via hash doesn't exist *)
          assert (not (String.equal file_hash input_file_hash)); (* otherwise mapping via hash would've been found *)
          M.debug_noloc ~category:Witness "file hash mismatch: %s (%s vs %s)" location.file_name file_hash input_file_hash; (* TODO: convert to warning once tests are fixed *)
          location.file_name (* use original file *)
        | None, Some file -> (* original file doesn't exist but mapping via hash exists *)
          file (* use mapping via hash *)
        | Some file_hash, Some file -> (* original file exists and mapping via hash exists also *)
          if not (String.equal file_hash input_file_hash) then
            M.debug_noloc ~category:Witness "file hash mismatch: %s (%s vs %s)" location.file_name file_hash input_file_hash; (* TODO: convert to warning once tests are fixed *)
          if not (String.equal file location.file_name) then
            M.debug_noloc ~category:Witness "file ambiguous: %s vs %s" location.file_name file; (* TODO: convert to warning once tests are fixed *)
          location.file_name (* use original file, arbitrarily *)
        | None, None -> (* original file doesn't exist and mapping via hash doesn't exist either *)
          location.file_name (* use original file, Locator won't find it though *)
      end
    | None ->
      M.warn_noloc ~category:Witness "file missing from input_file_hashes: %s" location.file_name;
      location.file_name
  in
  {
    file;
    line = location.line;
    column = Option.value location.column ~default:1;
    byte = -1;
    endLine = -1;
    endColumn = -1;
    endByte = -1;
    synthetic = false;
  }

module ValidationResult =
struct
  (* constructor order is important for the chain lattice *)
  type result =
    | Confirmed
    | Unconfirmed
    | Refuted
    | ParseError
  [@@deriving enum, show]

  module ChainParams =
  struct
    let n () = max_result - 1
    let names i = show_result (Option.get (result_of_enum i))
  end
  include Lattice.Chain (ChainParams)
end

(* TODO: record *)
let cnt_confirmed = ref 0
let cnt_unconfirmed = ref 0
let cnt_refuted = ref 0
let cnt_unchecked = ref 0
let cnt_unsupported = ref 0
let cnt_error = ref 0
let cnt_disabled = ref 0

module Validator (R: ResultQuery.SpecSysSol2) =
struct
  open R
  open SpecSys

  module Locator = WitnessUtil.Locator (EQSys.LVar)
  module LvarS = Locator.ES
  module WitnessInvariant = WitnessUtil.YamlInvariant (FileCfg)
  module InvariantParser = WitnessUtil.InvariantParser
  module TransitionInvariantParser = TransitionInvariant.InvariantParser (InvariantParser)
  module VR = ValidationResult
  module FundecH = GobHashtbl.Make (CilType.Fundec)

  let validate () =
    let location_locator = Locator.create () in
    let loop_locator = Locator.create () in
    (* TODO: add all CFG nodes, not just live ones from lh, like UnassumeAnalysis *)
    LHT.iter (fun ((n, _) as lvar) _ ->
        Option.iter (fun loc ->
            Locator.add location_locator loc lvar
          ) (WitnessInvariant.location_location n);
        Option.iter (fun loc ->
            Locator.add loop_locator loc lvar
          ) (WitnessInvariant.loop_location n)
      ) lh;
    let location_file_hashes = WitnessUtil.FileHashes.of_locator location_locator in
    let loop_file_hashes = WitnessUtil.FileHashes.of_locator loop_locator in

    let inv_parser = InvariantParser.create FileCfg.file in

    let yaml = match GobResult.Syntax.(Fpath.of_string (GobConfig.get_string "witness.yaml.validate") >>= Yaml_unix.of_file) with
      | Ok yaml -> yaml
      | Error (`Msg m) ->
        Logs.error "Yaml_unix.of_file: %s" m;
        Svcomp.errorwith "witness missing"
    in
    let yaml_entries = yaml |> GobYaml.list |> BatResult.get_ok in

    cnt_confirmed := 0;
    cnt_unconfirmed := 0;
    cnt_refuted := 0;
    cnt_unchecked := 0;
    cnt_unsupported := 0;
    cnt_error := 0;
    cnt_disabled := 0;

    let validate_entry (entry: YamlWitnessType.Entry.t): unit =
      let input_file_hashes = WitnessUtil.FileHashes.of_yaml_metadata entry.metadata in
      let target_type = YamlWitnessType.EntryType.entry_type entry.entry_type in

      let validate_lvars_invariant ~loc ~lvars inv =
        let msgLoc: M.Location.t = CilLocation loc in
        match InvariantParser.parse_cabs inv with
        | Ok inv_cabs ->
          (* do parse_cil at most once per function *)
          let memo = FundecH.create 1 in (* loc should just be in one function *)
          let parse_cil fundec =
            InvariantParser.parse_cil inv_parser ~fundec ~loc inv_cabs
          in

          let result = LvarS.fold (fun ((n, _) as lvar) (acc: VR.t) ->
              let fundec = Node.find_fundec n in

              let result: VR.result = match FundecH.find_or_add_default_delayed ~default:parse_cil memo fundec with
                | Ok inv_exp ->
                  begin match Queries.eval_bool {f = (fun (type a) (q: a Queries.t) -> ask_local lvar q)} inv_exp with
                    | `Bot -> Option.get (VR.result_of_enum (VR.bot ())) (* dead code *)
                    | `Lifted true -> Confirmed
                    | `Lifted false -> Refuted
                    | `Top -> Unconfirmed
                  end
                | Error e ->
                  ParseError
              in
              VR.join acc (VR.result_to_enum result)
            ) lvars (VR.bot ())
          in

          begin match Option.get (VR.result_of_enum result) with
            | Confirmed ->
              incr cnt_confirmed;
              M.success ~category:Witness ~loc:msgLoc "invariant confirmed: %s" inv
            | Unconfirmed ->
              incr cnt_unconfirmed;
              M.warn ~category:Witness ~loc:msgLoc "invariant unconfirmed: %s" inv
            | Refuted ->
              incr cnt_refuted;
              M.error ~category:Witness ~loc:msgLoc "invariant refuted: %s" inv
            | ParseError ->
              incr cnt_error;
              M.error ~category:Witness ~loc:msgLoc "CIL couldn't parse invariant: %s" inv;
              M.info ~category:Witness ~loc:msgLoc "invariant has undefined variables or side effects: %s" inv
          end
        | Error e ->
          incr cnt_error;
          M.error ~category:Witness ~loc:msgLoc "Frontc couldn't parse invariant: %s" inv;
          M.info ~category:Witness ~loc:msgLoc "invariant has invalid syntax: %s" inv
      in

      let validate_lvars_transition_invariant ~loc ~lvars inv =
        let msgLoc: M.Location.t = CilLocation loc in

        match TransitionInvariantParser.parse_cabs inv with
        | Ok inv_cabs ->
          (* do parse_cil at most once per function *)
          let memo = FundecH.create 1 in (* loc should just be in one function *)
          let parse_cil fundec =
            TransitionInvariantParser.parse_cil inv_parser ~fundec ~loc inv_cabs
          in

          let (n, _) = LvarS.choose lvars in (* TODO: fix node hack *)
          let fundec = Node.find_fundec n in

          let result: VR.result = match FundecH.find_or_add_default_delayed ~default:parse_cil memo fundec with
            | Ok inv_exp ->
              (* Join over all (unrolled) nodes at a location to generate a sound transition invariant.
                 Required because transitions can (and do) go from one unrolled node to another and
                 just disjuncting their transition invariants doesn't account for transitions between them. *)
              let local = LvarS.fold (fun lvar acc ->
                  let local = try LHT.find lh lvar with Not_found -> Spec.D.bot () in
                  Spec.D.join acc local
                ) lvars (Spec.D.bot ())
              in
              begin match Queries.eval_transition_bool {f = (fun (type a) (q: a Queries.t) -> ask_local_node n ~local q)} inv_exp with
                | `Bot -> Option.get (VR.result_of_enum (VR.bot ())) (* dead code *)
                | `Lifted true -> Confirmed
                | `Lifted false -> Refuted
                | `Top -> Unconfirmed
              end
            | Error e ->
              ParseError
          in

          begin match result with
            | Confirmed ->
              incr cnt_confirmed;
              M.success ~category:Witness ~loc:msgLoc "invariant confirmed: %s" inv
            | Unconfirmed ->
              incr cnt_unconfirmed;
              M.warn ~category:Witness ~loc:msgLoc "invariant unconfirmed: %s" inv
            | Refuted ->
              incr cnt_refuted;
              M.error ~category:Witness ~loc:msgLoc "invariant refuted: %s" inv
            | ParseError ->
              incr cnt_error;
              M.error ~category:Witness ~loc:msgLoc "CIL couldn't parse invariant: %s" inv;
              M.info ~category:Witness ~loc:msgLoc "invariant has undefined variables or side effects: %s" inv
          end
        | Error e ->
          incr cnt_error;
          M.error ~category:Witness ~loc:msgLoc "Frontc couldn't parse invariant: %s" inv;
          M.info ~category:Witness ~loc:msgLoc "invariant has invalid syntax: %s" inv
      in

      let validate_invariant_set (invariant_set: YamlWitnessType.InvariantSet.t) =

        let validate_location_invariant (location_invariant: YamlWitnessType.InvariantSet.LocationInvariant.t) =
          let loc = loc_of_location ~file_hashes:location_file_hashes ~input_file_hashes location_invariant.location in
          let inv = location_invariant.value in

          match Locator.find_opt location_locator loc with
          | Some lvars ->
            validate_lvars_invariant ~loc ~lvars inv
          | None ->
            incr cnt_error;
            M.warn ~category:Witness ~loc:(CilLocation loc) "couldn't locate invariant: %s" inv;
        in

        let validate_loop_invariant (loop_invariant: YamlWitnessType.InvariantSet.LoopInvariant.t) =
          let loc = loc_of_location ~file_hashes:loop_file_hashes ~input_file_hashes loop_invariant.location in
          let inv = loop_invariant.value in

          match Locator.find_opt loop_locator loc with
          | Some lvars ->
            validate_lvars_invariant ~loc ~lvars inv
          | None ->
            incr cnt_error;
            M.warn ~category:Witness ~loc:(CilLocation loc) "couldn't locate invariant: %s" inv;
        in

        let validate_loop_transition_invariant (loop_transition_invariant: YamlWitnessType.InvariantSet.LoopTransitionInvariant.t) =
          let loc = loc_of_location ~file_hashes:loop_file_hashes ~input_file_hashes loop_transition_invariant.location in
          let inv = loop_transition_invariant.value in

          match Locator.find_opt loop_locator loc with
          | Some lvars ->
            validate_lvars_transition_invariant ~loc ~lvars inv
          | None ->
            incr cnt_error;
            M.warn ~category:Witness ~loc:(CilLocation loc) "couldn't locate invariant: %s" inv;
        in

        let validate_invariant (invariant: YamlWitnessType.InvariantSet.Invariant.t) =
          let target_type = YamlWitnessType.InvariantSet.InvariantType.invariant_type invariant.invariant_type in
          match invariant_type_enabled target_type, invariant.invariant_type with
          | true, LocationInvariant ({labels = (None | Some []); _} as x) ->
            validate_location_invariant x
          | true, LoopInvariant ({labels = (None | Some []); _} as x) ->
            validate_loop_invariant x
          | true, LoopTransitionInvariant ({labels = (None | Some []); _} as x) ->
            validate_loop_transition_invariant x
          | false, (LocationInvariant _ | LoopInvariant _ | LoopTransitionInvariant _) ->
            incr cnt_disabled;
            M.info_noloc ~category:Witness "disabled invariant of type %s" target_type
          | _ ->
            incr cnt_unsupported;
            M.warn_noloc ~category:Witness "cannot validate invariant of type %s" target_type
        in

        let validate_invariant_kind (invariant_kind: YamlWitnessType.InvariantSet.InvariantKind.t) =
          let target_type = YamlWitnessType.InvariantSet.InvariantKind.invariant_kind invariant_kind in
          match invariant_kind with
          | Invariant x ->
            validate_invariant x
          | _ ->
            incr cnt_unsupported;
            M.warn_noloc ~category:Witness "cannot validate invariant of kind %s" target_type
        in

        List.iter validate_invariant_kind invariant_set.content
      in

      let validate_ghost_instrumentation (ghost_instrumentation: YamlWitnessType.GhostInstrumentation.t) =
        ()
      in

      let validate_violation_sequence (violation_sequence: YamlWitnessType.ViolationSequence.t) =
        (* TODO: update cnt-s appropriately (needs access to SV-COMP result pre-witness validation) *)
        (* Nothing needs to be checked here!
           If program is correct and we can prove it, we output true, which counts as refutation of violation witness.
           If program is correct and we cannot prove it, we output unknown.
           If program is incorrect, we output unknown. *)
        ()
      in

      match entry_type_enabled target_type, entry.entry_type with
      | true, InvariantSet x ->
        validate_invariant_set x
      | true, GhostInstrumentation ({ghost_variables = []; ghost_updates = []} as x) ->
        validate_ghost_instrumentation x
      | true, ViolationSequence x ->
        validate_violation_sequence x
      | false, (InvariantSet _ | GhostInstrumentation _ | ViolationSequence _) ->
        incr cnt_disabled;
        M.info_noloc ~category:Witness "disabled entry of type %s" target_type
      | _ ->
        incr cnt_unsupported;
        M.warn_noloc ~category:Witness "cannot validate entry of type %s" target_type
    in

    List.iter (fun yaml_entry ->
        match YamlWitnessType.Entry.of_yaml yaml_entry with
        | Ok entry ->
          validate_entry entry
        | Error (`Msg e) ->
          incr cnt_error;
          M.error_noloc ~category:Witness "couldn't parse entry: %s" e
      ) yaml_entries;

    M.msg_group Info ~category:Witness "witness validation summary" [
      (Pretty.dprintf "confirmed: %d" !cnt_confirmed, None);
      (Pretty.dprintf "unconfirmed: %d" !cnt_unconfirmed, None);
      (Pretty.dprintf "refuted: %d" !cnt_refuted, None);
      (Pretty.dprintf "error: %d" !cnt_error, None);
      (Pretty.dprintf "unchecked: %d" !cnt_unchecked, None);
      (Pretty.dprintf "unsupported: %d" !cnt_unsupported, None);
      (Pretty.dprintf "disabled: %d" !cnt_disabled, None);
      (Pretty.dprintf "total validation entries: %d" (!cnt_confirmed + !cnt_unconfirmed + !cnt_refuted + !cnt_unchecked + !cnt_unsupported + !cnt_error + !cnt_disabled), None);
    ];

    match GobConfig.get_bool "witness.yaml.strict" with
    | true when !cnt_error > 0 ->
      Error "witness error"
    | true when !cnt_unsupported > 0 ->
      Error "witness unsupported"
    | true when !cnt_disabled > 0 ->
      Error "witness disabled"
    | _ when !cnt_refuted > 0 ->
      (* Refuted only when assuming the invariant is reachable. *)
      (* Ok (Svcomp.Result.False None) *) (* Wasn't a problem because valid*->correctness->false gave 0 points under old validator track scoring schema: https://doi.org/10.1007/978-3-031-22308-2_8. *)
      Ok Svcomp.Result.Unknown (* Now valid*->correctness->false gives 1p (negative) points under new validator track scoring schema: https://doi.org/10.1007/978-3-031-57256-2_15. *)
    | _ when !cnt_unconfirmed > 0 ->
      Ok Unknown
    | _ ->
      Ok True

  let validate = Timing.wrap "yaml witness validate" validate
end
