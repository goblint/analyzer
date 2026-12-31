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
    [lost].  The supported storage
    is local scalars and local arrays indexed by constants or plain local
    scalars that have not escaped.

    For variable-length arrays, the length is only known symbolically, as the
    expression in the declaration. While the variables in it keep the value
    they had there, comparing an index with the same expression tells whether
    all elements have been covered.

    Blocks allocated by [malloc (n * sizeof (pthread_t))] are treated like
    variable-length arrays, if the abstract block stands for a single concrete
    one (see [ana.malloc.unique_address_count]) and its address has not been
    made available to other threads, unknown functions or callees.
    {!ThreadEscape} does not consider allocated blocks, so this is tracked
    here. [calloc] is not supported, as base joins the thread IDs with the
    initial zeros, so [EvalThread] is always unknown. *)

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

(* The smart operations cannot be used: they evaluate the pivots in both states, but [D.join] has no access to integer values.
   Instead, [move_partition_pivots] partitions by the index when a loop starts, such that both states at the loop head usually have the same pivot. *)
module PoolArray = ArrayDomain.PartitionedWithLength (Slot)
module Arrays = MapDomain.PatriciaMapBot (Basetype.Variables) (PoolArray)
module Scalars = MapDomain.PatriciaMapBot (Basetype.Variables) (TIDs)
module UnsafeVars = EscapeDomain.EscapedVars
module MustVars = SetDomain.Reverse (EscapeDomain.EscapedVars)

(** Allocated block for thread handles: number of elements as an expression * whether it may be accessible from elsewhere.

    Handles in a block are only tracked while all of the following hold:
    - The abstract block stands for a single concrete one, i.e. not [IsMultiple]. Otherwise, writing a handle would not overwrite the previous one.
    - It is not exposed: only the current thread can access it, and only through pointers which base knows.
      Every transfer function which can make the address available elsewhere must call [expose_block], which gives up the block for good.
    - The length, if known, is an upper bound for the number of elements, in terms of the current values of its variables.
      Fewer elements are fine, as the length is only used to conclude that an index is past the end.
      If a negative [int] is converted to [size_t] for the allocation, it is assumed to fail, so there are no elements.

    Addresses which are read as integers through a pointer or union (e.g. [*(long * )&ids]) are not noticed. *)
module Block = Lattice.Prod (Lattice.Flat (Basetype.CilExp)) (BoolDomain.MayBool)
module Blocks = MapDomain.PatriciaMapBot (Basetype.Variables) (Block)

module Spec =
struct
  include Analyses.IdentitySpec

  let name () = "threadJoinsPool"

  module Meta = Lattice.Prod3 (TIDs) (UnsafeVars) (Lattice.Prod (MustVars) (Blocks))
  (** Partitioned arrays * scalar handles * (lost obligations * unsafe roots * (variable-length arrays whose length is still the value of the expression in their type * allocated blocks)). *)
  module D = Lattice.Prod3 (Arrays) (Scalars) (Meta)
  include Analyses.ValueContexts (D)
  module G = Lattice.Lift (BoolDomain.MustBool)
  module V = TIDV
  module P = IdentityP (D)

  let empty_state () = (Arrays.empty (), Scalars.empty (), (TIDs.empty (), UnsafeVars.empty (), (MustVars.empty (), Blocks.empty ())))

  let arrays (a, _, _) = a
  let scalars (_, s, _) = s
  let unsafe (_, _, (_, u, _)) = u
  let known_lengths (_, _, (_, _, (k, _))) = k
  let blocks (_, _, (_, _, (_, b))) = b

  let with_arrays a (_, s, m) = (a, s, m)
  let with_scalars s (a, _, m) = (a, s, m)

  let with_known_lengths k (a, s, (lost, unsafe, (_, b))) = (a, s, (lost, unsafe, (k, b)))
  let with_blocks b (a, s, (lost, unsafe, (k, _))) = (a, s, (lost, unsafe, (k, b)))

  let add_lost tids (a, s, (lost, unsafe, lengths)) =
    (a, s, (TIDs.join lost tids, unsafe, lengths))

  let add_unsafe_var v (a, s, (lost, unsafe, lengths)) =
    (a, s, (lost, UnsafeVars.add v unsafe, lengths))

  let array_threads a =
    Slot.threads (PoolArray.fold_left Slot.join (Slot.bot ()) a)

  let outstanding normalize (arrays, scalars, (lost, _, _)) =
    let tids = Scalars.fold (fun _ -> TIDs.join) scalars lost in
    Arrays.fold (fun _ a acc -> TIDs.join acc (array_threads (normalize a))) arrays tids

  type length =
    | Constant of Z.t
    | Symbolic of exp (** Length of a variable-length array, evaluated at its declaration. *)

  let array_info typ =
    match Cil.unrollType typ with
    | TArray (element, Some length, _) when ValueDomain.Compound.is_thread_type element ->
      begin match Cil.getInteger (Cil.constFold true length) with
        | Some length -> Some (Constant length)
        | None -> Some (Symbolic length)
      end
    | _ -> None

  let symbolic_length v =
    match array_info v.vtype with
    | Some (Symbolic length) -> Some length
    | Some (Constant _)
    | None -> None

  (* The value of an escaped variable can change between any two uses, by
     another thread or an unknown function. Then [ids[i]] need not be the same
     slot, although [i] is syntactically equal to itself. *)
  let can_partition_by ask v =
    Cil.isIntegralType v.vtype && not (BaseUtil.is_volatile v) && not (BaseUtil.is_global ask v)

  let supported_index ask index =
    match Cil.stripCasts index with
    | Lval (Var v, NoOffset) -> can_partition_by ask v
    | _ -> Cil.isConstant index

  (** Whether [length] only depends on local scalars, whose changes are noticed by {!forget_lengths}. *)
  let rec trackable_length ask length =
    match length with
    | Const _ -> true
    | Lval (Var v, NoOffset) -> can_partition_by ask v
    | CastE (_, typ, e) -> Cil.isIntegralType typ && trackable_length ask e
    | BinOp ((PlusA | MinusA | Mult), e1, e2, _) -> trackable_length ask e1 && trackable_length ask e2
    | _ -> false

  (** The length of the variable-length array or allocated block [v], if it is still the value of the resulting expression.
      An allocated block may also be shorter. *)
  let known_length ask st v =
    let length =
      match Blocks.find_opt v (blocks st) with
      | Some (`Lifted length, _) -> Some length
      | Some _ -> None
      | None when MustVars.mem v (known_lengths st) -> symbolic_length v
      | None -> None
    in
    match length with
    | Some length when trackable_length ask length -> Some length
    | _ -> None

  let forget_lengths changed st =
    let unchanged length = not (List.exists changed (Basetype.CilExp.get_vars length)) in
    let known = known_lengths st in
    let st =
      if MustVars.is_empty known then st
      else if MustVars.is_bot known then with_known_lengths (MustVars.empty ()) st
      else with_known_lengths (MustVars.filter (fun v -> Option.fold ~none:false ~some:unchanged (symbolic_length v)) known) st
    in
    if Blocks.is_empty (blocks st) then st
    else
      let forget = function
        | (`Lifted length, exposed) when not (unchanged length) -> (`Top, exposed)
        | block -> block
      in
      with_blocks (Blocks.map forget (blocks st)) st

  (** Remove outer casts which do not change the value, as comparisons of the resulting expressions are about mathematical integers.
      For example, [(unsigned long) i] is not [i] if [i] may be negative. *)
  let rec strip_exact_casts (ask: Queries.ask) exp =
    match exp with
    | CastE (_, typ, e) when Cil.isIntegralType typ && Cil.isIntegralType (Cilfacade.typeOf e) ->
      let exact =
        IntDomain.Size.is_cast_injective ~from_type:(Cilfacade.typeOf e) ~to_type:typ ||
        match ask.f (Queries.EvalInt e) with
        | `Lifted i ->
          let min, max = IntDomain.Size.range (Cilfacade.get_ikind typ) in
          GobOption.exists2 (fun l u -> Z.leq min l && Z.leq u max) (IntDomain.IntDomTuple.minimal i) (IntDomain.IntDomTuple.maximal i)
        | `Bot
        | `Top -> false
      in
      if exact then strip_exact_casts ask e else exp
    | _ -> exp

  let equal_values ask e1 e2 =
    Basetype.CilExp.equal (strip_exact_casts ask e1) (strip_exact_casts ask e2)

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
    | Element of varinfo * Z.t option * exp (* array, constant length, index *)

  let storage_root = function
    | Scalar v | Element (v, _, _) -> v

  let points_to_thread typ =
    match Cil.unrollType typ with
    | TPtr (typ, _) -> ValueDomain.Compound.is_thread_type typ
    | _ -> false

  (** The element of an allocated block accessed by [Mem pointer], if it is known exactly. *)
  let block_element (ask: Queries.ask) st pointer =
    let base, index =
      match Cil.stripCasts pointer with
      | BinOp ((PlusPI | IndexPI), base, index, typ) when points_to_thread typ -> base, index
      | base -> base, Cil.zero
    in
    if Blocks.is_empty (blocks st) || not (supported_index ask index) then None
    else
      let addresses = ask.f (Queries.MayPointTo base) in
      if AD.is_top addresses then None
      else
        (* Dereferencing a null pointer is undefined, so ignore that a failed allocation returns it. *)
        match AD.elements (AD.remove NullPtr addresses) with
        | [Addr (v, offset)] when ValueDomain.Offs.cmp_zero_offset offset = `MustZero && not (ask.f (Queries.IsMultiple v)) ->
          begin match Blocks.find_opt v (blocks st) with
            | Some (_, false) -> Some (Element (v, None, index))
            | _ -> None
          end
        | _ -> None

  let direct_storage ask st lval =
    match normalize_lval lval with
    | Var v, NoOffset when ValueDomain.Compound.is_thread_type v.vtype -> Some (Scalar v)
    | Var v, Index (index, NoOffset) when supported_index ask index ->
      begin match array_info v.vtype with
        | Some (Constant length) -> Some (Element (v, Some length, index))
        | Some (Symbolic _) -> Some (Element (v, None, index))
        | None -> None
      end
    | Mem pointer, NoOffset as lval when ValueDomain.Compound.is_thread_type (Cilfacade.typeOfLval lval) -> block_element ask st pointer
    | _ -> None

  (* A cast through a narrower type can change the handle. *)
  let rec storage_of_exp ask st = function
    | Lval lval -> direct_storage ask st lval
    | CastE (_, typ, e) when Cil.typeSig typ = Cil.typeSig (Cilfacade.typeOf e) -> storage_of_exp ask st e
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
          | None ->
            let length = match length with
              | Some length -> ValueDomain.SizeDomain.of_int length
              | None ->
                let value = Option.map (fun length -> ask.f (Queries.EvalInt length)) (known_length ask st v) in
                match Option.bind value Queries.ID.to_int with
                | Some length -> ValueDomain.SizeDomain.of_int length
                | None -> ValueDomain.SizeDomain.top ()
            in
            PoolArray.make length (Slot.empty ())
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
    || ask.f (Queries.IsMultiple v)
    || match Blocks.find_opt v (blocks st) with
    | Some (_, exposed) -> exposed
    | None -> BaseUtil.is_global ask v

  let is_thread_storage_root v =
    ValueDomain.Compound.is_thread_type v.vtype || Option.is_some (array_info v.vtype)

  let poison_var v st =
    match Arrays.find_opt v (arrays st), Scalars.find_opt v (scalars st) with
    | Some a, _ ->
      with_arrays (Arrays.remove v (arrays st)) (add_lost (array_threads a) st)
    | None, Some tids ->
      with_scalars (Scalars.remove v (scalars st)) (add_lost tids st)
    | None, None -> st

  let expose_block v st =
    with_blocks (Blocks.add v (`Top, true) (blocks st)) (poison_var v st)

  let poison_all st =
    let blocks = Blocks.map (fun _ -> (`Top, true)) (blocks st) in
    (Arrays.empty (), Scalars.empty (), (outstanding Fun.id st, UnsafeVars.top (), (MustVars.empty (), blocks)))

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
    (* Whether [rhs] is the last index of the variable-length array [v], which has at least one element. *)
    let at_symbolic_end v =
      match strip_exact_casts ask rhs, known_length ask st v with
      | BinOp (MinusA, e, one, _), Some length ->
        GobOption.exists (Z.equal Z.one) (Cil.getInteger one) && equal_values ask e length
      | _ -> false
    in
    let update v a =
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
      | _ when at_symbolic_end v -> PoolArray.partition_by_last a pivot
      | _ -> a
    in
    with_arrays (Arrays.mapi update (arrays st)) st

  let invalidate_partition_variables (ask: Queries.ask) variables st =
    let st = forget_lengths (fun v -> UnsafeVars.mem v variables) st in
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
          if is_thread_storage_root v then add_unsafe_var v (poison_var v st)
          else if Blocks.mem v (blocks st) then expose_block v st
          else st
        ) vars st

  let invalidate_addresses ask addresses st =
    if AD.is_top addresses then poison_all st
    else invalidate_vars ask (UnsafeVars.of_list (AD.to_var_may addresses)) st

  let overwrite_lval (ask: Queries.ask) lval st =
    match direct_storage ask st lval, normalize_lval lval with
    | Some storage, _ -> lose_slot ask storage st
    | None, (Var v, _) -> poison_var v st
    | None, (Mem _, _) -> invalidate_addresses ask (ask.f (Queries.MayPointTo (AddrOf lval))) st

  let invalidate_lval ask lval st =
    let st = overwrite_lval ask lval st in
    match normalize_lval lval with
    | Var variable, NoOffset ->
      invalidate_partition_variables ask (UnsafeVars.singleton variable) st
    | _ -> st

  (** Whether only the current thread and functions it calls directly with the address can access the target of [lval]. *)
  let is_private_lval (ask: Queries.ask) lval =
    let is_private v = not (BaseUtil.is_global ask v) in
    match normalize_lval lval with
    | Var v, _ -> is_private v
    | Mem _, _ as lval ->
      let addresses = ask.f (Queries.MayPointTo (AddrOf lval)) in
      not (AD.is_top addresses) && not (AD.may_be_unknown addresses) && List.for_all is_private (AD.to_var_may addresses)

  let expose_reachable_blocks (ask: Queries.ask) exp st =
    let addresses = ask.f (Queries.ReachableFrom exp) in
    if AD.is_top addresses then Blocks.fold (fun v _ st -> expose_block v st) (blocks st) st
    else List.fold_left (fun st v -> if Blocks.mem v (blocks st) then expose_block v st else st) st (AD.to_var_may addresses)

  (** Integers are not tracked as addresses, so expose blocks whose address is converted to one. *)
  let expose_converted_blocks ask exp st =
    if Blocks.is_empty (blocks st) then st
    else
      let converted = ref [] in
      let visitor = object
        inherit nopCilVisitor
        method! vexpr = function
          | CastE (_, typ, e) when Cil.isArithmeticType typ && Cil.isPointerType (Cilfacade.typeOf e) ->
            converted := e :: !converted;
            DoChildren
          | _ -> DoChildren
      end
      in
      ignore (visitCilExpr visitor exp);
      List.fold_left (fun st e -> expose_reachable_blocks ask e st) st !converted

  (** Expose blocks whose address is made available elsewhere by assigning [rhs] to [lval]. *)
  let expose_assigned_blocks ask lval rhs st =
    if Blocks.is_empty (blocks st) then st
    else
      let st = expose_converted_blocks ask rhs st in
      if Cil.isArithmeticType (Cilfacade.typeOf rhs) || is_private_lval ask lval then st
      else expose_reachable_blocks ask rhs st

  let assign man lval rhs =
    let ask = Analyses.ask_of_man man in
    let st = expose_assigned_blocks ask lval rhs man.local in
    let st =
      match direct_storage ask st lval, storage_of_exp ask st rhs with
      | Some destination, Some source -> transfer_copy ask destination source st
      | _ -> overwrite_lval ask lval (poison_exp_owners rhs st)
    in
    let st = match normalize_lval lval with
      | Var variable, NoOffset -> forget_lengths (CilType.Varinfo.equal variable) st
      | _ -> st
    in
    match normalize_lval lval with
    | Var _, NoOffset when Arrays.is_empty (arrays st) -> st
    | Var variable, NoOffset when can_partition_by ask variable ->
      move_partition_pivots ask variable rhs st
    | Var variable, NoOffset ->
      invalidate_partition_variables ask (UnsafeVars.singleton variable) st
    | _ -> st

  (** Pairs [(e1, e2)] such that [e1 >= e2] holds if [exp] evaluates to [tv]. *)
  let rec lower_bounds exp tv =
    match exp with
    | UnOp (LNot, e, _) -> lower_bounds e (not tv)
    | BinOp ((Lt | Le), e1, e2, _) -> if tv then [(e2, e1)] else [(e1, e2)]
    | BinOp ((Gt | Ge), e1, e2, _) -> if tv then [(e1, e2)] else [(e2, e1)]
    | BinOp (Eq, e1, e2, _) when tv -> [(e1, e2); (e2, e1)]
    | BinOp (Ne, e1, e2, _) when not tv -> [(e1, e2); (e2, e1)]
    | _ -> []

  (* When a loop over a variable-length array ends, its index has reached the
     length. Intervals cannot express this, so use the loop condition. *)
  let branch man exp tv =
    let st = man.local in
    if Arrays.is_empty (arrays st) || MustVars.is_empty (known_lengths st) && Blocks.is_empty (blocks st) then st
    else
      let ask = Analyses.ask_of_man man in
      (* [exp] may be from [Events.SplitBranch] and contain allocated blocks, whose types need not match their offsets. *)
      let is_integral e =
        match Cilfacade.typeOf e with
        | typ -> Cil.isIntegralType typ
        | exception Cilfacade.TypeOfError _ -> false
      in
      let bounds = List.filter (fun (e, _) -> is_integral e) (lower_bounds exp tv) in
      let update v a =
        match known_length ask st v with
        | Some length ->
          List.fold_left (fun a (index, bound) ->
              if equal_values ask bound length then
                PoolArray.drop_covered_partition a (equal_values ask index)
              else a
            ) a bounds
        | None -> a
      in
      with_arrays (Arrays.mapi update (arrays st)) st

  (* Only called for variable-length arrays. Each execution of the declaration
     creates a new array, so the handles in the previous one are gone. *)
  let vdecl man v =
    let st = man.local in
    if is_thread_storage_root v then
      let st = poison_var v st in
      match symbolic_length v with
      | Some length when trackable_length (Analyses.ask_of_man man) length && not (MustVars.is_bot (known_lengths st)) ->
        with_known_lengths (MustVars.add v (known_lengths st)) st
      | _ -> st
    else st

  (** The number [n] of handles in an allocation of size [n * sizeof (pthread_t)]. *)
  let allocated_handles size =
    let is_thread_size = function
      | SizeOf typ -> ValueDomain.Compound.is_thread_type typ
      | SizeOfE e -> ValueDomain.Compound.is_thread_type (Cilfacade.typeOf e)
      | _ -> false
    in
    match size with
    | BinOp (Mult, count, size, _) when is_thread_size size -> Some count
    | BinOp (Mult, size, count, _) when is_thread_size size -> Some count
    | size when is_thread_size size -> Some Cil.one
    | _ -> None

  (* If a negative [n] is converted to [size_t], the allocation would need
     almost the entire address space. It fails, so there are no elements and
     [n] itself may be used as the length. This does not hold for [long], for
     which the multiplication can wrap around to a small size. *)
  let strip_size_cast count =
    match count with
    | CastE (_, typ, e) when Cil.isIntegralType (Cilfacade.typeOf e) && Cilfacade.get_ikind typ = !kindOfSizeOf ->
      let range ik = IntDomain.Size.range ik in
      if Z.geq (fst (range (Cilfacade.get_ikind (Cilfacade.typeOf e)))) (fst (range IInt)) && Z.gt (snd (range !kindOfSizeOf)) (snd (range IUInt)) then e
      else count
    | _ -> count

  (* If the multiplication overflows, there are fewer elements than [count].
     This is fine, as the length is only used to conclude that an index is
     past the end. *)
  let allocate_block man lval count st =
    let ask = Analyses.ask_of_man man in
    let count = strip_size_cast count in
    match ask.f (Queries.AllocVar Heap) with
    | `Lifted v when Blocks.mem v (blocks st) && ask.f (Queries.IsMultiple v) -> expose_block v st
    | `Lifted v when not (ask.f (Queries.IsMultiple v)) ->
      let length = if trackable_length ask count then `Lifted count else `Top in
      with_blocks (Blocks.add v (length, not (is_private_lval ask lval)) (blocks st)) (poison_var v st)
    | _ -> st

  let store_spawned ask ~multiple lval tid st =
    let tids = TIDs.singleton tid in
    match Option.bind lval (direct_storage ask st) with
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
    match storage_of_exp ask st id with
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
    let st = List.fold_left (fun st exp -> expose_converted_blocks ask exp st) st args in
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

  let tid_exited_cleanly man tid =
    match man.global tid with
    | `Lifted true -> not (man.ask (Queries.MayBeCancelled tid)) (* may terminate before joining its children *)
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
    match storage_of_exp ask st id with
    | Some owner -> lose_slot ask owner st
    | None -> poison_exp_owners id st

  let special man lval f args =
    let ask = Analyses.ask_of_man man in
    let desc = LibraryFunctions.find f in
    let invalidate_result st = match lval with Some lval -> invalidate_lval ask lval st | None -> st in
    match desc.special args, f.vname with
    | ThreadJoin {thread = id; ret_var}, _ ->
      let st = join_direct ask id man.local in
      let result = ask.f (Queries.MayPointTo ret_var) in
      (* Only the result itself is written, not what its (possibly uninitialized) old value points to. *)
      let st = if AD.is_null result then st else invalidate_addresses ask result st in
      invalidate_result st
    | ThreadCreate {arg; _}, _ ->
      let st = if created_with_nondefault_attributes ask args then add_lost (TIDs.top ()) man.local else man.local in
      let st = expose_converted_blocks ask arg st in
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
      (* The thread remains joinable, so its owner keeps the obligation. See [tid_exited_cleanly]. *)
      invalidate_result man.local
    | Malloc size, _ ->
      let st = invalidate_arguments ask args (invalidate_result man.local) in
      begin match lval, allocated_handles size with
        | Some lval, Some count -> allocate_block man lval count st
        | _ -> st
      end
    | _, _ -> invalidate_arguments ask args (invalidate_result man.local)

  (* A callee's local index can partition a caller's array. Forget such
     pivots when the frame ends, and before reusing varinfos in recursion. *)
  let forget_frame ask f st =
    let locals = f.sformals @ f.slocals in
    let is_local v = List.exists (CilType.Varinfo.equal v) locals in
    let st = forget_lengths is_local st in
    if Arrays.is_empty (arrays st) && Scalars.is_empty (scalars st) then st
    else
      let st = List.fold_left (fun st v -> poison_var v st) st locals in
      if Arrays.is_empty (arrays st) then st
      else invalidate_partition_variables ask (UnsafeVars.of_list locals) st

  let return man exp f =
    let ask = Analyses.ask_of_man man in
    if ThreadReturn.is_current ask then record_thread_exit man;
    let st = Option.fold ~none:man.local ~some:(fun exp -> expose_converted_blocks ask exp man.local) exp in
    forget_frame ask f st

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
    | Some lval ->
      let ask = Analyses.ask_of_man man in
      let st = man.local in
      let st =
        if Blocks.is_empty (blocks st) || is_private_lval ask lval then st
        else expose_reachable_blocks f_ask (Lval (ReturnUtil.return_lval ())) st
      in
      invalidate_lval ask lval st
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
