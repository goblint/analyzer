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

  let source_anchor (v: varinfo) =
    let loc = v.vdecl in
    try
      let source = BatFile.with_file_in loc.file BatIO.read_all in
      let rec line_start offset remaining =
        if remaining <= 1 then offset
        else
          match String.index_from_opt source offset '\n' with
          | Some newline -> line_start (newline + 1) (remaining - 1)
          | None -> raise Not_found
      in
      let first = line_start 0 loc.line in
      let last = Option.value (String.index_from_opt source first '\n') ~default:(String.length source) in
      let rec skip_space i =
        if i < last && (source.[i] = ' ' || source.[i] = '\t') then skip_space (i + 1) else i
      in
      let first = skip_space first in
      if first = last then None
      else Some (`O [
          ("offset", yaml_int first);
          ("text", `String (String.sub source first (last - first)));
        ])
    with Sys_error _ | Invalid_argument _ | Not_found ->
      M.warn_noloc ~category:Witness "cannot construct source anchor for concurrency witness object %s" v.vname;
      None

  let object_bytes (v: varinfo) =
    try `Float (float_of_int (Cilfacade.bytesSizeOf v.vtype))
    with Cil.SizeOfError _ -> `Null

  let id prefix (v: varinfo) = prefix ^ v.vname

  let lock_kind (v: varinfo) =
    let typ = CilType.Typ.show v.vtype in
    if BatString.exists typ "rwlock" then Some "rwlock"
    else if BatString.exists typ "mutex" then Some "mutex"
    else None

  let entry ~task ~(ask: Queries.ask) =
    let globals =
      List.filter_map (function
          | GVar (v, _, _) when not (Cil.isFunctionType v.vtype) -> Some v
          | _ -> None
        ) !Cilfacade.current_file.globals
    in
    let protected = ref [] in
    let protected_vars = Hashtbl.create 17 in
    let lock_vars = Hashtbl.create 17 in
    List.iter (fun global ->
        let locks = ask.f (MustProtectingLocks {global; kind = Queries.ProtectionKind.ReadWrite}) in
        if not (LockDomain.MustLockset.is_all locks) then
          LockDomain.MustLockset.iter (fun (lock, offset) ->
              match offset, source_anchor global, source_anchor lock, lock_kind lock with
              | `NoOffset, Some global_anchor, Some lock_anchor, Some kind ->
                Hashtbl.replace lock_vars lock.vid (lock, lock_anchor, kind);
                Hashtbl.replace protected_vars global.vid (global, global_anchor);
                protected := (global, global_anchor, lock) :: !protected
              | _ -> ()
            ) locks
      ) globals;
    let object_fields =
      Hashtbl.fold (fun _ (global, anchor) objects ->
          (id "object_" global, `O [
              ("kind", `String "global"); ("name", `String global.vname);
              ("site", anchor); ("instances", `String "one");
              ("bytes", object_bytes global);
            ]) :: objects
        ) protected_vars []
      @ Hashtbl.fold (fun _ (lock, anchor, _) objects ->
          (id "lock_object_" lock, `O [
              ("kind", `String "global"); ("name", `String lock.vname);
              ("site", anchor); ("instances", `String "one");
              ("bytes", object_bytes lock);
            ]) :: objects
        ) lock_vars []
    in
    let region_fields =
      Hashtbl.fold (fun _ (global, _) regions ->
          (id "region_" global, `O [
              ("object", `String (id "object_" global));
              ("offset", yaml_int 0); ("length", `Null);
            ]) :: regions
        ) protected_vars []
    in
    let lock_fields =
      Hashtbl.fold (fun _ (lock, _, kind) locks ->
          (id "lock_" lock, `O [
              ("object", `String (id "lock_object_" lock));
              ("kind", `String kind);
            ]) :: locks
        ) lock_vars []
    in
    let facts =
      List.mapi (fun i (global, _, lock) ->
          `O [
            ("id", `String (Printf.sprintf "protects_%d" (i + 1)));
            ("predicate", `String "protects"); ("during", `String "whole");
            ("lock", `String (id "lock_" lock));
            ("region", `String (id "region_" global));
          ]
        ) !protected
    in
    let main_entry = Option.value (List.nth_opt (GobConfig.get_string_list "mainfun") 0) ~default:"main" in
    let metadata = Entry.concurrency_metadata ~task in
    `O [
      ("entry_type", `String entry_type);
      ("metadata", YamlWitnessType.Metadata.to_yaml metadata);
      ("content", `O [
          ("extension_version", `String "0.2");
          ("compilation", `O [
              ("target", `String (target ()));
              ("flags", `A (List.map (fun flag -> `String flag) (GobConfig.get_string_list "pre.cppflags")));
            ]);
          ("threads", `O [("main", `O [("kind", `String "main"); ("entry", `String main_entry)])]);
          ("points", `O []); ("objects", `O object_fields); ("regions", `O region_fields);
          ("locks", `O lock_fields); ("epochs", `O [("whole", `O [("kind", `String "whole")])]);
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
              | {var_opt = Some var; offs_opt = Some offs; kind = Write} ->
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
                | {var_opt = Some var; offs_opt = Some offs; kind = Read} ->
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
        yaml_entries @ [Concurrency.entry ~task ~ask:{Queries.f = R.ask_global}]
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
