(** Analysis of memory accesses ([access]). *)

module LF = LibraryFunctions
open GoblintCil
open Analyses
open GobConfig


(** Access analyzer without base --- this is the new standard *)
module Spec =
struct
  include Analyses.DefaultSpec

  let name () = "access"

  module D = Lattice.Unit
  include Analyses.ValueContexts(D)

  module V =
  struct
    include Node
    let is_write_only _ = true
  end
  module G = AccessDomain.EventSet

  let collect_local = ref false
  let emit_single_threaded = ref false

  (** Library functions that give a stream memory or functions of the program, e.g., a buffer. *)
  let stream_of_program_functions = ["setvbuf"; "setbuf"; "setbuffer"; "fmemopen"; "open_memstream"; "open_wmemstream"; "fopencookie"; "funopen"]

  (** Whether the program may give a stream its own memory or functions: it uses one of [stream_of_program_functions]. *)
  let program_streams = ref true

  let uses_program_streams (file: file) =
    let found = ref false in
    let visitor = object
      inherit nopCilVisitor
      method! vvrbl v =
        if List.mem v.vname stream_of_program_functions then found := true;
        SkipChildren
    end
    in
    visitCilFileSameGlobals visitor file;
    !found

  let rec is_stream_type t =
    match t with
    | TNamed ({tname = "FILE"; _}, _) | TComp ({cname = "_IO_FILE"; _}, _) -> true
    | TNamed ({ttype; _}, _) -> is_stream_type ttype
    | _ -> false

  let init _ =
    collect_local := get_bool "witness.yaml.enabled" &&
                     (get_bool "witness.invariant.accessed" || List.mem "x_c2rust_concurrency" (get_string_list "witness.yaml.entry-types"));
    let activated = get_string_list "ana.activated" in
    emit_single_threaded := List.mem (ModifiedSinceSetjmp.Spec.name ()) activated || List.mem (PoisonVariables.Spec.name ()) activated || List.mem (UseAfterFree.Spec.name ()) activated (* TODO: some of these don't have access as dependency *);
    if !collect_local then program_streams := uses_program_streams !Cilfacade.current_file

  let do_access (man: (D.t, G.t, C.t, V.t) man) (kind:AccessKind.t) (atomic:bool) (reach:bool) (e:exp) =
    if M.tracing then M.trace "access" "do_access %a %a %B" d_exp e AccessKind.pretty kind reach;
    let reach_or_mpt: _ Queries.t = if reach then ReachableFrom e else MayPointTo e in
    let ad = man.ask reach_or_mpt in
    man.emit (Access {exp=e; ad; kind; atomic; reach})

  (** Three access levels:
      + [deref=false], [reach=false] - Access [exp] without dereferencing, used for all normal reads and all function call arguments.
      + [deref=true], [reach=false] - Access [exp] by dereferencing once (may-point-to), used for lval writes and shallow special accesses.
      + [deref=true], [reach=true] - Access [exp] by dereferencing transitively (reachable), used for deep special accesses. *)
  let access_one_top ?(force=false) ?(deref=false) ?(atomic=false) man (kind: AccessKind.t) reach exp =
    if M.tracing then M.traceli "access" "access_one_top %a (kind = %a, reach = %B, deref = %B)" CilType.Exp.pretty exp AccessKind.pretty kind reach deref;
    if force || !collect_local || !emit_single_threaded || ThreadFlag.has_ever_been_multi (Analyses.ask_of_man man) then (
      if deref && Cil.isPointerType (Cilfacade.typeOf exp) then (* avoid dereferencing integers to unknown pointers, which cause many spurious type-based accesses *)
        do_access man kind atomic reach exp;
      if M.tracing then M.tracei "access" "distribute_access_exp";
      Access.distribute_access_exp (do_access man Read false false) exp;
      if M.tracing then M.traceu "access" "distribute_access_exp";
    );
    if M.tracing then M.traceu "access" "access_one_top"


  (** We just lift start state, global and dependency functions: *)
  let startstate v = ()
  let threadenter man ~multiple lval f args = [()]
  let exitstate  v = ()
  let context man fd d = ()


  (** Transfer functions: *)

  let vdecl man v =
    access_one_top man Read false (SizeOf v.vtype);
    man.local

  let assign man lval rval : D.t =
    (* ignore global inits *)
    if !AnalysisState.global_initialization then man.local else begin
      access_one_top ~deref:true man Write false (AddrOf lval);
      access_one_top man Read false rval;
      man.local
    end

  let branch man exp tv : D.t =
    access_one_top man Read false exp;
    man.local

  let return man exp fundec : D.t =
    Option.iter (access_one_top man Read false) exp;
    man.local

  let body man f : D.t =
    man.local

  let asm man outs ins clobbers : D.t =
    if asm_ignored () then
      DefaultSpec.asm man outs ins clobbers
    else (
      List.iter (fun lval -> access_one_top ~deref:true man Write false (AddrOf lval)) outs;
      List.iter (access_one_top man Read false) ins;
      (* With a "memory" clobber, the memory reachable from the inputs may be read and written, like the arguments of an unknown function. *)
      if asm_clobbers_memory clobbers then (
        List.iter (access_one_top ~deref:true man Read true) ins;
        List.iter (access_one_top ~deref:true man Write true) ins
      );
      man.local
    )

  let special man lv f arglist : D.t =
    let desc = LF.find f in
    match desc.special arglist with
    (* TODO: remove Lock/Unlock cases when all those libraryfunctions use librarydescs and don't read mutex contents *)
    | Lock _
    | Unlock _ ->
      man.local
    | _ ->
      LibraryDesc.Accesses.iter desc.accs (fun {kind; deep = reach; atomic} exp ->
          access_one_top ~deref:true ~atomic man kind reach exp (* access dereferenced using special accesses *)
        ) arglist;
      Option.iter (fun x -> access_one_top ~deref:true man Write false (AddrOf x)) lv;
      List.iter (access_one_top man Read false) arglist; (* always read all argument expressions without dereferencing *)
      man.local

  let enter man lv f args : (D.t * D.t) list =
    [(man.local,man.local)]

  let combine_env man lval fexp f args fc au f_ask =
    (* These should be in enter, but enter cannot emit events, nor has fexp argument *)
    access_one_top man Read false fexp;
    List.iter (access_one_top man Read false) args;
    au

  let combine_assign man lv fexp f args fc al f_ask =
    Option.iter (fun lval -> access_one_top ~deref:true man Write false (AddrOf lval)) lv;
    man.local


  let threadspawn man  ~multiple lval f args fman =
    (* must explicitly access thread ID lval because special to pthread_create doesn't if singlethreaded before *)
    Option.iter (fun lval ->
        access_one_top ~force:true ~deref:true man Write false (AddrOf lval) (* must force because otherwise doesn't if singlethreaded before *)
      ) lval;
    man.local

  let query man (type a) (q: a Queries.t): a Queries.result =
    match q with
    | MayAccessed ->
      (man.global man.node: G.t)
    | _ -> Queries.Result.top q

  let rec is_atomic_type t =
    hasAttribute "atomic" (typeAttrsOuter t) || (* C11 _Atomic *)
    match t with
    | TNamed ({tname = "atomic_flag" | "atomic_t"; _}, _) -> true
    | TNamed ({ttype; _}, attrs) -> is_atomic_type (typeAddAttributes attrs ttype)
    | _ -> false

  (** Possible atomicities of an access to the pointees of [exp].
      Library accesses can be flagged atomic, but accesses to objects of atomic type are atomic by their lvalue type.
      Deep accesses reach objects of unknown type, so they may be either. *)
  let atomicities ~atomic ~reach exp =
    if atomic then
      [true]
    else if reach then
      [false; true]
    else
      match Cil.unrollType (Cilfacade.typeOf exp) with
      | TPtr (t, _) -> [is_atomic_type t]
      | _ -> [false; true]
      | exception Cilfacade.TypeOfError _ -> [false; true]

  let event man e oman =
    match e with
    | Events.Access {exp; ad; kind; atomic; reach} when !collect_local && !AnalysisState.postsolving ->
      let atomicities = atomicities ~atomic ~reach exp in
      let multi = ThreadFlag.is_currently_multi (Analyses.ask_of_man man) in (* threadflag query in post-threadspawn man *)
      let locks = oman.ask MustLockset in (* must use original (pre-assign, etc) man queries *)
      let read_locks = oman.ask MustReadLockset in
      let per_element = oman.ask (PerElementLocks exp) in
      (* A field of a null pointer has an unknown address, which is no object's: like an access to the null pointer
         itself, an access to it is not an access to memory that an unknown pointer may point to. *)
      let ad =
        match exp with
        | AddrOf (Mem p, _) | StartOf (Mem p, _) when not reach && Queries.AD.mem UnknownPtr ad && not (Queries.AD.mem UnknownPtr (oman.ask (MayPointTo p))) ->
          Queries.AD.remove UnknownPtr ad
        | _ -> ad
      in
      (* The FILE object of a stream, and the memory reachable from it, belong to the library (C11 7.21.3), unless the
         program gives a stream its own memory or functions: accesses through a stream are not to the program's memory,
         even if Goblint does not know the stream, e.g., stderr. *)
      let ad =
        match Cil.unrollType (Cilfacade.typeOf exp) with
        | TPtr (t, _) when is_stream_type t && not !program_streams -> Queries.AD.remove UnknownPtr ad
        | _ -> ad
        | exception Cilfacade.TypeOfError _ -> ad
      in
      let add_all var_opt offs_opt es =
        List.fold_left (fun es atomic ->
            G.add ({var_opt; offs_opt; kind; atomic; multi; locks; read_locks; per_element}: AccessDomain.Event.t) es
          ) es atomicities
      in
      let events = Queries.AD.fold (fun addr es ->
          match addr with
          | Queries.AD.Addr.Addr (var, offs) ->
            let coffs = ValueDomain.Offs.to_cil offs in
            add_all (Some var) (Some coffs) es
          | UnknownPtr ->
            add_all None None es
          | _ -> es
        ) ad (G.empty ())
      in
      man.sideg man.node events
    | _ ->
      man.local
end

let _ =
  MCP.register_analysis (module Spec : MCPSpec)
