(** Join-coverage analysis for thread handles stored in arrays ([threadJoinsPool]).

    A concrete, joinable thread created by the current thread gives rise to one
    outstanding obligation.  For supported local [pthread_t] objects, that
    obligation starts in the scalar or array slot passed to [pthread_create].
    A direct copy transfers the obligation to the destination. Joining the
    current owner consumes the obligation.

    Array slots are represented by a length-aware partitioned array domain.
    This lets a creation loop establish that every element contains an
    obligation and a subsequent join loop establish that every element has
    consumed it.  Abstract thread IDs may be non-unique: distinct dynamic
    instances remain distinguished by their canonical array slots.

    Whenever canonical storage is overwritten, escapes, is passed to an
    unsupported operation, or cannot be represented precisely enough, its
    obligations are moved to the permanent [lost] set.  A thread ID is only
    reported as must-joined if no instance of it remains in a slot or in
    [lost].  This is the coverage condition missing from the proof of concept
    in https://github.com/goblint/analyzer/pull/1180.  The supported storage
    is local scalars and fixed-size local arrays indexed by constants or
    plain local scalars that have not escaped. *)

open GoblintCil
open Analyses

module TID = ThreadIdDomain.Thread
module TIDs = ConcDomain.ThreadSet
module MustTIDs = ConcDomain.FiniteMustThreadSet
module AD = Queries.AD

(** [PartitionedWithLength] skips weak writes to bottom segments because
    they contain no indices. An existing slot with no obligation must still
    accept a later write, so represent it by [`Lifted (TIDs.empty ())]. *)
module Slot =
struct
  include Lattice.LiftBot (TIDs)

  let threads = function
    | `Bot -> TIDs.empty ()
    | `Lifted tids -> tids

  let empty () = `Lifted (TIDs.empty ())

  let materialize = function
    | `Bot -> empty ()
    | slot -> slot

  let name () = "outstanding thread joins"
  let invalidate_abstract_value _ = top ()
  let smart_join _ _ = join
  let smart_widen _ _ = widen
  let smart_leq _ _ = leq
end

module PoolArray = ArrayDomain.PartitionedWithLength (Slot)
module Arrays = MapDomain.PatriciaMapBot (Basetype.Variables) (PoolArray)
module Scalars = MapDomain.PatriciaMapBot (Basetype.Variables) (TIDs)
module UnsafeVars = EscapeDomain.EscapedVars

module Spec =
struct
  include Analyses.IdentitySpec

  let name () = "threadJoinsPool"

  module Meta = Lattice.Prod (TIDs) (UnsafeVars)
  (** Partitioned arrays * scalar handles * (lost obligations * unsafe roots). *)
  module D = Lattice.Prod3 (Arrays) (Scalars) (Meta)
  include Analyses.ValueContexts (D)
  module G = Lattice.Lift (BoolDomain.MustBool)
  module V = TIDV
  module P = IdentityP (D)

  let empty_state () = (Arrays.empty (), Scalars.empty (), (TIDs.empty (), UnsafeVars.empty ()))

  let arrays (a, _, _) = a
  let scalars (_, s, _) = s
  let unsafe (_, _, (_, u)) = u

  let with_arrays a (_, s, m) = (a, s, m)
  let with_scalars s (a, _, m) = (a, s, m)

  let add_lost tids (a, s, (lost, unsafe)) =
    (a, s, (TIDs.join lost tids, unsafe))

  let add_unsafe_var v (a, s, (lost, unsafe)) =
    (a, s, (lost, UnsafeVars.add v unsafe))

  let array_threads a =
    Slot.threads (PoolArray.fold_left Slot.join (Slot.bot ()) a)

  let outstanding normalize (arrays, scalars, (lost, _)) =
    let tids = Scalars.fold (fun _ -> TIDs.join) scalars lost in
    Arrays.fold (fun _ a acc -> TIDs.join acc (array_threads (normalize a))) arrays tids

  let rec is_thread_type = function
    | TNamed ({tname = "pthread_t"; _}, _) -> true
    | TNamed ({ttype; _}, _) -> is_thread_type ttype
    | _ -> false

  let array_info typ =
    match Cil.unrollType typ with
    | TArray (element, Some length, _)
      when is_thread_type element -> Cil.getInteger (Cil.constFold true length)
    | _ -> None

  (* The value of an escaped variable can change between any two uses, by
     another thread or an unknown function. Then [ids[i]] need not be the same
     slot, although [i] is syntactically equal to itself. *)
  let can_partition_by ask v =
    not v.vglob && Cil.isIntegralType v.vtype && not (BaseUtil.is_volatile v) && not (ThreadEscape.has_escaped ask v)

  let supported_index ask index =
    match Cil.stripCasts index with
    | Lval (Var v, NoOffset) -> can_partition_by ask v
    | _ -> Cil.isConstant index

  let normalize_lval lval =
    match lval with
    | Mem pointer, NoOffset ->
      begin match Cil.stripCasts pointer with
        (* A byte access through a cast pointer is not a handle copy. *)
        | AddrOf target when Cil.typeSig (Cilfacade.typeOfLval lval) = Cil.typeSig (Cilfacade.typeOfLval target) -> target
        | _ -> lval
      end
    | _ -> lval

  type storage =
    | Scalar of varinfo
    | Element of varinfo * Z.t * exp (* array, length, index *)

  let storage_root = function
    | Scalar v | Element (v, _, _) -> v

  let direct_storage ask lval =
    match normalize_lval lval with
    | Var v, NoOffset when is_thread_type v.vtype -> Some (Scalar v)
    | Var v, Index (index, NoOffset) when supported_index ask index ->
      Option.map (fun length -> Element (v, length, index)) (array_info v.vtype)
    | _ -> None

  (* A cast through a narrower type can change the handle. *)
  let rec storage_of_exp ask = function
    | Lval lval -> direct_storage ask lval
    | CastE (_, typ, e) when Cil.typeSig typ = Cil.typeSig (Cilfacade.typeOf e) -> storage_of_exp ask e
    | _ -> None

  let index_value_of_eval = function
    | `Lifted i -> ValueDomain.IndexDomain.lift i
    | `Bot -> ValueDomain.IndexDomain.bot ()
    | `Top -> ValueDomain.IndexDomain.top ()

  let index_value (ask: Queries.ask) index =
    index_value_of_eval (ask.f (Queries.EvalInt index))

  (* Replacing a slot returns its old obligations. The caller must transfer
     them, record them as lost, or discharge them with a matching join. *)
  let replace_slot (ask: Queries.ask) storage tids st =
    match storage with
    | Scalar v ->
      let old = Scalars.find v (scalars st) in
      let updated =
        if TIDs.is_empty tids then Scalars.remove v (scalars st)
        else Scalars.add v tids (scalars st)
      in
      old, with_scalars updated st
    | Element (v, length, index) ->
      match Arrays.find_opt v (arrays st) with
      | None when TIDs.is_empty tids -> TIDs.empty (), st
      | current ->
        let a = match current with
          | None -> PoolArray.make (ValueDomain.SizeDomain.of_int length) (Slot.empty ())
          | Some a when TIDs.is_empty tids -> a
          | Some a ->
            (* The map is sparse. A path without an array binding can join
               one where a segment had no indices. That segment can now
               contain slots, so a weak create must be able to write it. *)
            PoolArray.map Slot.materialize a
        in
        let vdask = Queries.to_value_domain_ask ask in
        let ai = Some index, index_value ask index in
        let old = PoolArray.get ~checkBounds:false vdask a ai in
        let a = PoolArray.set vdask a ai (`Lifted tids) in
        Slot.threads old, with_arrays (Arrays.add v a (arrays st)) st

  let overwrite_slot ask storage tids st =
    let old, st = replace_slot ask storage tids st in
    add_lost old st

  let lose_slot ask storage st = overwrite_slot ask storage (TIDs.empty ()) st

  let var_is_unsafe (ask: Queries.ask) st v =
    UnsafeVars.is_top (unsafe st)
    || UnsafeVars.mem v (unsafe st)
    || v.vglob
    || ask.f (Queries.IsMultiple v)
    || ThreadEscape.has_escaped ask v

  let is_thread_storage_root v =
    is_thread_type v.vtype || Option.is_some (array_info v.vtype)

  let poison_var v st =
    match Arrays.find_opt v (arrays st), Scalars.find_opt v (scalars st) with
    | Some a, _ ->
      with_arrays (Arrays.remove v (arrays st)) (add_lost (array_threads a) st)
    | None, Some tids ->
      with_scalars (Scalars.remove v (scalars st)) (add_lost tids st)
    | None, None -> st

  let poison_all st =
    (Arrays.empty (), Scalars.empty (), (outstanding Fun.id st, UnsafeVars.top ()))

  let transfer_copy ask destination source st =
    match destination, source with
    | Scalar x, Scalar y when CilType.Varinfo.equal x y -> st
    | Element (x, _, i), Element (y, _, j) when CilType.Varinfo.equal x y && Queries.must_be_equal ask i j -> st
    | _ when var_is_unsafe ask st (storage_root destination) ->
      st |> lose_slot ask source |> lose_slot ask destination
    | _ ->
      (* Both handles still exist in C, but only the destination owns the
         obligation. Reusing the source is safe, and joining a stale copy
         cannot discharge another instance with the same abstract ID. *)
      let live, st = replace_slot ask source (TIDs.empty ()) st in
      overwrite_slot ask destination live st

  let poison_exp_owners exp st =
    List.fold_left (fun st v -> poison_var v st) st (Basetype.CilExp.get_vars exp)

  let movement_for_assignment (ask: Queries.ask) variable rhs pivot =
    try
      let typ = Cilfacade.typeOf pivot in
      let ik = Cilfacade.get_ikind typ in
      let moved = Basetype.CilExp.replace variable rhs pivot in
      let one = Cil.kinteger ik 1 in
      (* Equality in C arithmetic alone does not establish a unit move in
         index order. For example, 0u - 1 is larger than every valid index. *)
      let min, max = IntDomain.Size.range ik in
      let step op bound =
        not (Queries.may_be_equal ask pivot (Cil.kintegerCilint ik bound))
        && Queries.must_be_equal ask moved (BinOp (op, pivot, one, typ))
      in
      if step PlusA max then
        Some 1
      else if step MinusA min then
        Some (-1)
      else
        None
    with Cilfacade.TypeOfError _ ->
      None

  let move_partition_pivots (ask: Queries.ask) variable rhs st =
    let vdask = Queries.to_value_domain_ask ask in
    let move = movement_for_assignment ask variable rhs in
    (* [move_if_affected] checks array bounds before shifting the pivot.
       Check once more in the post-assignment integer state so that the final
       i++ of a loop collapses the now-complete partition. *)
    let post_vdask =
      { vdask with
        eval_int = (fun e -> vdask.eval_int (Basetype.CilExp.replace variable rhs e))
      }
    in
    (* A completed creation loop has become [Joint live].  At a boundary reset
       of a subsequent join loop, repartition that value around the new
       induction variable.  Entry and back-edge states then use the same
       pivot, so the ordinary lattice join preserves the processed-prefix (or
       suffix) invariant. *)
    let pivot = Lval (Var variable, NoOffset) in
    let value = post_vdask.eval_int pivot in
    let at_boundary length =
      match Queries.ID.to_int value, ValueDomain.SizeDomain.to_int length with
      | Some i, _ when Z.equal i Z.zero -> true
      | Some i, Some length -> Z.equal i (Z.pred length)
      | _ -> false
    in
    let update a =
      let a = PoolArray.move_if_affected vdask a variable move in
      let a = PoolArray.move_if_affected post_vdask a variable (fun _ -> Some 0) in
      (* For a nonuniform array, preserve all segments. In particular,
         [ids[0]] may already own a thread when the loop starts at [i = 0].
         Following [i] lets us distinguish that overwrite from later writes. *)
      match PoolArray.length a with
      | Some length when at_boundary length ->
        let all = `Lifted (array_threads a) in
        let uniform = PoolArray.fold_left (fun acc s -> acc && (Slot.is_bot s || Slot.equal s all)) true a in
        if uniform then
          PoolArray.set post_vdask (PoolArray.make length all) (Some pivot, index_value_of_eval value) all
        else PoolArray.replace_constant_pivot post_vdask a pivot
      | _ -> a
    in
    with_arrays (Arrays.map update (arrays st)) st

  let invalidate_partition_variables (ask: Queries.ask) variables st =
    let vdask = Queries.to_value_domain_ask ask in
    let invalidate a =
      List.fold_left (fun a variable ->
          if UnsafeVars.mem variable variables then
            PoolArray.move_if_affected vdask a variable (fun _ -> None)
          else a
        ) a (PoolArray.get_vars_in_e a)
    in
    with_arrays (Arrays.map invalidate (arrays st)) st

  let invalidate_vars ask vars st =
    if UnsafeVars.is_top vars then
      poison_all st
    else
      let st = invalidate_partition_variables ask vars st in
      UnsafeVars.fold (fun v st ->
          if is_thread_storage_root v then add_unsafe_var v (poison_var v st) else st
        ) vars st

  let invalidate_addresses ask addresses st =
    if AD.is_top addresses then poison_all st
    else invalidate_vars ask (UnsafeVars.of_list (AD.to_var_may addresses)) st

  let overwrite_lval (ask: Queries.ask) lval st =
    match direct_storage ask lval, normalize_lval lval with
    | Some storage, _ -> lose_slot ask storage st
    | None, (Var v, _) -> poison_var v st
    | None, (Mem _, _) -> invalidate_addresses ask (ask.f (Queries.MayPointTo (AddrOf lval))) st

  let invalidate_lval ask lval st =
    let st = overwrite_lval ask lval st in
    match normalize_lval lval with
    | Var variable, NoOffset ->
      invalidate_partition_variables ask (UnsafeVars.singleton variable) st
    | _ -> st

  let assign man lval rhs =
    let ask = Analyses.ask_of_man man in
    let st =
      match direct_storage ask lval, storage_of_exp ask rhs with
      | Some destination, Some source -> transfer_copy ask destination source man.local
      | _ -> overwrite_lval ask lval (poison_exp_owners rhs man.local)
    in
    match normalize_lval lval with
    | Var _, NoOffset when Arrays.is_empty (arrays st) -> st
    | Var variable, NoOffset when can_partition_by ask variable ->
      move_partition_pivots ask variable rhs st
    | Var variable, NoOffset ->
      invalidate_partition_variables ask (UnsafeVars.singleton variable) st
    | _ -> st

  let store_spawned ask ~multiple lval tid st =
    let tids = TIDs.singleton tid in
    match Option.bind lval (direct_storage ask) with
    | Some storage when not multiple && not (var_is_unsafe ask st (storage_root storage)) ->
      overwrite_slot ask storage tids st
    | _ ->
      (* The create still writes through its first argument even when we
         cannot track the new handle. Invalidate previous owners as well. *)
      let st = match lval with Some lv -> invalidate_lval ask lv st | None -> st in
      add_lost tids st

  let threadspawn man ~multiple lval f args fman =
    match fman.ask Queries.CurrentThreadId with
    | `Lifted tid -> store_spawned (Analyses.ask_of_man man) ~multiple lval tid man.local
    | `Bot
    | `Top -> add_lost (TIDs.top ()) man.local

  let join_direct (ask: Queries.ask) id st =
    match storage_of_exp ask id with
    | None -> poison_exp_owners id st
    | Some storage ->
      let live, st = replace_slot ask storage (TIDs.empty ()) st in
      if TIDs.is_empty live then st
      else
        let evaluated = ask.f (Queries.EvalThread id) in
        if not (TIDs.is_top evaluated) && TIDs.leq live evaluated then st
        else add_lost live st

  let invalidate_reachable (ask: Queries.ask) args st =
    List.fold_left (fun st arg ->
        if Cil.isArithmeticType (Cilfacade.typeOf arg) then st
        else (* pointers, but also structs containing them *)
          invalidate_addresses ask (ask.f (Queries.ReachableFrom arg)) st
      ) st args

  let invalidate_arguments ask args st =
    let st = List.fold_left (fun st exp -> poison_exp_owners exp st) st args in
    invalidate_reachable ask args st

  let created_with_nondefault_attributes (ask: Queries.ask) args =
    match args with
    | _thread :: attr :: _ when AD.is_null (ask.f (Queries.MayPointTo attr)) -> false
    | _ -> true

  let normalize_array_bounds (ask: Queries.ask) a =
    let vdask = Queries.to_value_domain_ask ask in
    List.fold_left (fun a variable ->
        PoolArray.move_if_affected vdask a variable (fun _ -> Some 0)
      ) a (PoolArray.get_vars_in_e a)

  let all_outstanding man =
    outstanding (normalize_array_bounds (Analyses.ask_of_man man)) man.local

  (* A cancelled thread may terminate at any cancellation point, without
     joining its children or publishing its final state. This must be recorded
     globally, because any thread may cancel, not just the one that joins.
     [UnknownThread] stands for the cancellation of an unknown thread. *)
  let record_cancellation man id =
    let tids = man.ask (Queries.EvalThread id) in
    if TIDs.is_top tids then man.sideg ThreadIdDomain.UnknownThread (`Lifted false)
    else TIDs.iter (fun tid -> man.sideg tid (`Lifted false)) tids

  let unknown_thread_cancelled man =
    match man.global ThreadIdDomain.UnknownThread with
    | `Bot
    | `Lifted true -> false
    | `Lifted false
    | `Top -> true

  let tid_exited_cleanly man tid =
    match man.global tid with
    | `Lifted true -> not (unknown_thread_cancelled man)
    | `Bot
    | `Lifted false
    | `Top -> false

  let all_created_joined_cleanly man =
    let created = man.ask Queries.CreatedThreads in
    not (TIDs.is_top created)
    && TIDs.is_empty (all_outstanding man)
    && TIDs.for_all (tid_exited_cleanly man) created

  (* Exit summaries describe each parent's own children. MustJoinedThreads
     is stronger: other instances of a non-unique parent may still have
     running children with the same abstract ID. *)
  let must_joined man current =
    let created = man.ask Queries.CreatedThreads in
    let outstanding = all_outstanding man in
    if TIDs.is_top created || TIDs.is_top outstanding then
      MustTIDs.empty ()
    else begin
      (* In the history domain a recursive descendant can share an ID with
         a direct child. Even a joined child can leave descendants running
         unless its exit summary establishes that it joined them all. *)
      let unresolved = TIDs.fold (fun tid acc ->
          if TIDs.mem tid acc || tid_exited_cleanly man tid then acc
          else TIDs.add tid acc
        ) created outstanding
      in
      let covered tid =
        TID.must_be_ancestor current tid
        && not (TIDs.mem tid unresolved)
        && not (TIDs.exists (fun parent -> TID.may_be_ancestor parent tid) unresolved)
      in
      TIDs.fold (fun tid joined ->
          match tid with
          | ThreadIdDomain.Thread ft when covered tid -> MustTIDs.add ft joined
          | _ -> joined
        ) created (MustTIDs.empty ())
    end

  let record_thread_exit man =
    match man.ask Queries.CurrentThreadId with
    | `Lifted tid -> man.sideg tid (`Lifted (all_created_joined_cleanly man))
    | `Bot
    | `Top -> ()

  let lose_detached_owner (ask: Queries.ask) id st =
    let st = add_lost (ask.f (Queries.EvalThread id)) st in
    match storage_of_exp ask id with
    | Some owner -> lose_slot ask owner st
    | None -> poison_exp_owners id st

  let special man lval f args =
    let ask = Analyses.ask_of_man man in
    let desc = LibraryFunctions.find f in
    let invalidate_result st = match lval with Some lval -> invalidate_lval ask lval st | None -> st in
    match desc.special args, f.vname with
    | ThreadJoin {thread = id; ret_var}, _ ->
      let st = join_direct ask id man.local in
      let st = if AD.is_null (ask.f (Queries.MayPointTo ret_var)) then st else invalidate_reachable ask [ret_var] st in
      invalidate_result st
    | ThreadCreate {arg; _}, _ ->
      let st = if created_with_nondefault_attributes ask args then add_lost (TIDs.top ()) man.local else man.local in
      let st = invalidate_reachable ask [arg] st in
      invalidate_result st
    | ThreadExit _, _ ->
      record_thread_exit man;
      man.local
    | _, "pthread_detach" ->
      let st = begin match args with
        | id :: _ -> lose_detached_owner ask id man.local
        | [] -> add_lost (TIDs.top ()) man.local
      end in
      invalidate_result st
    | _, "pthread_cancel" ->
      (* The thread remains joinable, so its owner keeps the obligation. *)
      List.iter (record_cancellation man) args;
      invalidate_result man.local
    | _, _ -> invalidate_arguments ask args (invalidate_result man.local)

  (* A callee's local index can partition a caller's array. Forget such
     pivots when the frame ends, and before reusing varinfos in recursion. *)
  let forget_frame ask f st =
    if Arrays.is_empty (arrays st) && Scalars.is_empty (scalars st) then st
    else
      let locals = f.sformals @ f.slocals in
      let st = List.fold_left (fun st v -> poison_var v st) st locals in
      if Arrays.is_empty (arrays st) then st
      else invalidate_partition_variables ask (UnsafeVars.of_list locals) st

  let return man exp f =
    let ask = Analyses.ask_of_man man in
    if ThreadReturn.is_current ask then record_thread_exit man;
    forget_frame ask f man.local

  let sync man _ =
    let ask = Analyses.ask_of_man man in
    with_arrays (Arrays.map (normalize_array_bounds ask) (arrays man.local)) man.local

  let enter man lval fexp f args =
    let ask = Analyses.ask_of_man man in
    let st = invalidate_arguments ask args man.local in
    [st, forget_frame ask f st]

  let asm man =
    poison_all man.local

  let combine_assign man lval fexp f args fc au f_ask =
    match lval with
    | Some lval -> invalidate_lval (Analyses.ask_of_man man) lval man.local
    | None -> man.local

  let event man event oman =
    match event with
    | Events.Escape escaped -> invalidate_vars (Analyses.ask_of_man man) escaped man.local
    | Events.Longjmped _ -> poison_all man.local
    | _ -> man.local

  let query man (type a) (q: a Queries.t): a Queries.result =
    match q with
    | Queries.MustJoinedThreads ->
      begin match man.ask Queries.CurrentThreadId with
        | `Lifted current -> must_joined man current
        | `Bot | `Top -> MustTIDs.empty ()
      end
    | Queries.MustBeSingleThreaded {since_start = false} ->
      begin match man.ask Queries.CurrentThreadId with
        | `Lifted tid when TID.is_main tid -> all_created_joined_cleanly man
        | `Lifted _
        | `Bot
        | `Top -> false
      end
    | _ -> Queries.Result.top q

  let startstate _ = empty_state ()
  let exitstate _ = empty_state ()
  let threadenter man ~multiple lval f args = [empty_state ()]
end

let _ =
  MCP.register_analysis ~dep:["base"; "threadid"; "threadreturn"; "escape"] (module Spec : MCPSpec)
