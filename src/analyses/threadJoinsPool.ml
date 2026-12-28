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
    [lost].

    The supported storage is local variables which have not escaped and
    allocated blocks (see below). A handle may be in a struct, and in an array
    indexed by constants or plain local scalars, but not in nested arrays or
    unions. Storage is identified by the variable and the fields leading to the
    handle, so writing to other fields does not affect it.

    For variable-length arrays, the length is only known symbolically, as the
    expression in the declaration. While the variables in it keep the value
    they had there, comparing an index with the same expression tells whether
    all elements have been covered.

    Blocks allocated by [malloc (n * sizeof (t))] are treated like
    variable-length arrays, if the abstract block stands for a single concrete
    one (see [ana.malloc.unique_address_count]) and its address has not been
    made available to other threads or unknown functions.
    {!ThreadEscape} does not consider allocated blocks, so this is tracked
    here. [calloc] is not supported, as base joins the thread IDs with the
    initial zeros, so [EvalThread] is always unknown.

    Functions can create and join threads in the storage of their callers. The
    state is about the variables of all frames, and pointers are resolved using
    the points-to information of base. Therefore, the state is just passed to
    the callee and back. Only lengths have to be translated: a parameter whose
    argument is the length of an array is added as another expression for it,
    and lengths in terms of parameters are expressed by the arguments on
    return. *)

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
(* Storage is identified by its variable and the fields leading to it, e.g. [workers[?].id]. At most one index is supported. *)
module Arrays = MapDomain.MapBot (Mval.Unit) (PoolArray)
module Scalars = MapDomain.MapBot (Mval.Unit) (TIDs)
module UnsafeVars = EscapeDomain.EscapedVars

(** Expressions which are upper bounds for the number of elements. Usually, all of them are equal to it. *)
module LengthExps = SetDomain.Reverse (SetDomain.ToppedSet (Basetype.CilExp) (struct let topname = "All expressions" end))
module Lengths = MapDomain.PatriciaMapBot (Basetype.Variables) (LengthExps)

(** Allocated block for thread handles: type of its elements * whether it may be accessible from elsewhere.

    Handles in a block are only tracked while all of the following hold:
    - The abstract block stands for a single concrete one, i.e. not [IsMultiple]. Otherwise, writing a handle would not overwrite the previous one.
    - It is not exposed: only the current thread can access it, and only through pointers which base knows.
      Every transfer function which can make the address available elsewhere must call [expose_block], which gives up the block for good.
    - It is accessed as an array of the type it has been allocated for.

    The lengths in {!Lengths} are upper bounds for the number of elements, in terms of the current values of their variables.
    Fewer elements are fine, as a length is only used to conclude that an index is past the end.
    If a negative [int] is converted to [size_t] for the allocation, it is assumed to fail, so there are no elements.

    Addresses which are read as integers through a pointer or union (e.g. [*(long * )&ids]) are not noticed. *)
module Block = Lattice.Prod (Lattice.Flat (CilType.Typ)) (BoolDomain.MayBool)
module Blocks = MapDomain.PatriciaMapBot (Basetype.Variables) (Block)

module Spec =
struct
  include Analyses.IdentitySpec

  let name () = "threadJoinsPool"

  module Meta = Lattice.Prod3 (TIDs) (UnsafeVars) (Lattice.Prod (Lengths) (Blocks))
  (** Partitioned arrays * scalar handles * (lost obligations * unsafe roots * (lengths of variable-length arrays and allocated blocks * allocated blocks)). *)
  module D = Lattice.Prod3 (Arrays) (Scalars) (Meta)
  include Analyses.ValueContexts (D)
  module G = Lattice.Lift (BoolDomain.MustBool)
  module V = TIDV
  module P = IdentityP (D)

  let empty_state () = (Arrays.empty (), Scalars.empty (), (TIDs.empty (), UnsafeVars.empty (), (Lengths.empty (), Blocks.empty ())))

  let arrays (a, _, _) = a
  let scalars (_, s, _) = s
  let unsafe (_, _, (_, u, _)) = u
  let lengths (_, _, (_, _, (l, _))) = l
  let blocks (_, _, (_, _, (_, b))) = b

  let with_arrays a (_, s, m) = (a, s, m)
  let with_scalars s (a, _, m) = (a, s, m)

  let with_lengths l (a, s, (lost, unsafe, (_, b))) = (a, s, (lost, unsafe, (l, b)))
  let with_blocks b (a, s, (lost, unsafe, (l, _))) = (a, s, (lost, unsafe, (l, b)))

  let add_lost tids (a, s, (lost, unsafe, lengths)) =
    (a, s, (TIDs.join lost tids, unsafe, lengths))

  let add_unsafe_var v (a, s, (lost, unsafe, lengths)) =
    (a, s, (lost, UnsafeVars.add v unsafe, lengths))

  let array_threads a =
    Slot.threads (PoolArray.fold_left Slot.join (Slot.bot ()) a)

  let outstanding normalize (arrays, scalars, (lost, _, _)) =
    let tids = Scalars.fold (fun _ -> TIDs.join) scalars lost in
    Arrays.fold (fun _ a acc -> TIDs.join acc (array_threads (normalize a))) arrays tids

  let rec is_thread_type = function
    | TNamed ({tname = "pthread_t"; _}, _) -> true
    | TNamed ({ttype; _}, _) -> is_thread_type ttype
    | _ -> false

  let rec contains_handles typ =
    is_thread_type typ ||
    match Cil.unrollType typ with
    | TArray (typ, _, _) -> contains_handles typ
    | TComp (comp, _) -> List.exists (fun f -> contains_handles f.ftype) comp.cfields
    | _ -> false

  let same_type typ1 typ2 = Cil.typeSig typ1 = Cil.typeSig typ2

  let constant_length length = Option.bind length (fun length -> Cil.getInteger (Cil.constFold true length))

  (** Length of a variable-length array for handles, evaluated at its declaration. *)
  let symbolic_length v =
    match Cil.unrollType v.vtype with
    | TArray (element, (Some length as l), _) when contains_handles element && Option.is_none (constant_length l) -> Some length
    | _ -> None

  (* The value of an escaped variable can change between any two uses, by
     another thread or an unknown function. Then [ids[i]] need not be the same
     slot, although [i] is syntactically equal to itself. *)
  let can_partition_by ask v =
    not v.vglob && Cil.isIntegralType v.vtype && not (is_thread_type v.vtype) && not (BaseUtil.is_volatile v) && not (ThreadEscape.has_escaped ask v)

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

  (** Expressions which are at least the length of the variable-length array or allocated block [v]. *)
  let known_lengths ask st v =
    match Lengths.find_opt v (lengths st) with
    | Some exps when not (LengthExps.is_bot exps) -> List.filter (trackable_length ask) (LengthExps.elements exps)
    | _ -> []

  let map_lengths f st =
    if Lengths.is_empty (lengths st) then st
    else
      let f exps = if LengthExps.is_bot exps then LengthExps.empty () else f exps in
      with_lengths (Lengths.map f (lengths st)) st

  let forget_lengths changed st =
    map_lengths (LengthExps.filter (fun length -> not (List.exists changed (Basetype.CilExp.get_vars length)))) st

  (** Remove outer casts which do not change the value, as comparisons of the resulting expressions are about mathematical integers.
      For example, [(unsigned long) i] is not [i] if [i] may be negative. *)
  let rec strip_exact_casts (ask: Queries.ask) exp =
    match exp with
    | CastE (_, typ, e) when Cil.isIntegralType typ && Cil.isIntegralType (Cilfacade.typeOf e) ->
      let min, max = IntDomain.Size.range (Cilfacade.get_ikind typ) in
      let within (l, u) = Z.leq min l && Z.leq u max in
      let exact =
        within (IntDomain.Size.range (Cilfacade.get_ikind (Cilfacade.typeOf e))) ||
        match ask.f (Queries.EvalInt e) with
        | `Lifted i -> GobOption.exists2 (fun l u -> within (l, u)) (IntDomain.IntDomTuple.minimal i) (IntDomain.IntDomTuple.maximal i)
        | `Bot
        | `Top -> false
      in
      if exact then strip_exact_casts ask e else exp
    | _ -> exp

  let equal_values ask e1 e2 =
    Basetype.CilExp.equal (strip_exact_casts ask e1) (strip_exact_casts ask e2)

  type storage =
    | Scalar of Mval.Unit.t
    | Element of Mval.Unit.t * Z.t option * exp (* storage with unit index, constant length, index *)

  let storage_mval = function
    | Scalar mval | Element (mval, _, _) -> mval

  let storage_root storage = fst (storage_mval storage)

  (** Type of [v], where allocated blocks are considered to be arrays. *)
  let root_type st v =
    match Blocks.find_opt v (blocks st) with
    | Some (`Lifted typ, _) -> Some (TArray (typ, None, []))
    | Some _ -> None
    | None -> Some v.vtype

  let rec unit_offset = function
    | NoOffset -> `NoOffset
    | Field (f, o) -> `Field (f, unit_offset o)
    | Index (_, o) -> `Index ((), unit_offset o)

  (** Whether writing to one of the offsets into the same object cannot change the other one. *)
  let rec disjoint_offsets (o1: Offset.Unit.t) (o2: Offset.Unit.t) =
    match o1, o2 with
    | `Field (f1, o1), `Field (f2, o2) when CilType.Fieldinfo.equal f1 f2 -> disjoint_offsets o1 o2
    | `Field (f1, _), `Field (f2, _) -> f1.fcomp.cstruct && CilType.Compinfo.equal f1.fcomp f2.fcomp
    | `Index (_, o1), `Index (_, o2) -> disjoint_offsets o1 o2
    | _, _ -> false

  (** The only object a pointer to [typ] may point to, as variable and offset, if [index] is added to [pointer].
      Only offsets with zero indices are used from base, because it does not account for the pointer type in pointer arithmetic. *)
  let pointed_object (ask: Queries.ask) st pointer index typ =
    let rec zero_offset (o: ValueDomain.Offs.t) =
      match o with
      | `NoOffset -> Some NoOffset
      | `Field (f, o) -> Option.map (fun o -> Field (f, o)) (zero_offset o)
      | `Index (i, o) when GobOption.exists (Z.equal Z.zero) (ValueDomain.IndexDomain.to_int i) -> Option.map (fun o -> Index (Cil.zero, o)) (zero_offset o)
      | `Index _ -> None
    in
    let rec add_index = function
      | Index (_, NoOffset) -> Some (Index (index, NoOffset))
      | Index (i, o) -> Option.map (fun o -> Index (i, o)) (add_index o)
      | Field (f, o) -> Option.map (fun o -> Field (f, o)) (add_index o)
      | NoOffset -> None
    in
    (* The first element of an array has the same address as the array. *)
    let rec descend offset at =
      if same_type at typ then Some offset
      else
        match Cil.unrollType at with
        | TArray (at, _, _) -> descend (Cil.addOffset (Index (Cil.zero, NoOffset)) offset) at
        | _ -> None
    in
    let addresses = ask.f (Queries.MayPointTo pointer) in
    if AD.is_top addresses then None
    else
      (* Dereferencing a null pointer is undefined, so ignore that a failed allocation returns it. *)
      match AD.elements (AD.remove NullPtr addresses) with
      | [Addr (v, offset)] when not (ask.f (Queries.IsMultiple v)) ->
        let offset = match offset with
          | `Field _ when Blocks.mem v (blocks st) -> `Index (ValueDomain.IndexDomain.of_int Z.zero, offset) (* base has no index for the first element of a block *)
          | _ -> offset
        in
        begin match zero_offset offset, root_type st v with
          | Some offset, Some root ->
            begin match descend offset (Cilfacade.typeOffset root offset) with
              | Some offset when Cil.isZero index -> Some (v, offset)
              | Some offset -> Option.map (fun offset -> (v, offset)) (add_index offset)
              | None
              | exception Cilfacade.TypeOfError _ -> None
            end
          | _, _ -> None
        end
      | _ -> None

  (** The object accessed by [lval], as variable and offset, if it is known exactly. *)
  let rec object_of_lval ask st = function
    | Var v, offset -> Some (v, offset)
    | Mem pointer, offset ->
      match Cilfacade.typeOfLval (Mem pointer, NoOffset) with
      | exception Cilfacade.TypeOfError _ -> None
      | typ ->
        let base = match Cil.stripCasts pointer with
          (* A byte access through a cast pointer is not a handle copy. *)
          | AddrOf target when same_type typ (Cilfacade.typeOfLval target) -> object_of_lval ask st target
          | BinOp ((PlusPI | IndexPI), pointer, index, pointer_typ) when same_type pointer_typ (TPtr (typ, [])) -> pointed_object ask st pointer index typ
          | pointer -> pointed_object ask st pointer Cil.zero typ
        in
        Option.map (fun (v, o) -> (v, Cil.addOffset offset o)) base

  (** The storage for a handle at an offset of a variable. *)
  let storage_of_object ask st (v, offset) =
    let rec go typ offset ~toplevel =
      match Cil.unrollType typ, offset with
      | _, NoOffset when is_thread_type typ -> Some None
      | TComp _, Field (f, offset) when f.fcomp.cstruct -> go f.ftype offset ~toplevel:false
      | TArray (typ, length, _), Index (index, offset) when supported_index ask index ->
        let length = constant_length length in
        begin match go typ offset ~toplevel:false with
          | Some None when toplevel || Option.is_some length -> Some (Some (length, index))
          | _ -> None (* multiple indices or unknown length *)
        end
      | _ -> None
    in
    match Option.bind (root_type st v) (fun typ -> go typ offset ~toplevel:true) with
    | Some (Some (length, index)) -> Some (Element ((v, unit_offset offset), length, index))
    | Some None -> Some (Scalar (v, unit_offset offset))
    | None -> None

  let direct_storage ask st lval =
    Option.bind (object_of_lval ask st lval) (storage_of_object ask st)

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
    | Scalar mval ->
      let old = Scalars.find mval (scalars st) in
      let updated =
        if TIDs.is_empty tids then Scalars.remove mval (scalars st)
        else Scalars.add mval tids (scalars st)
      in
      old, with_scalars updated st
    | Element ((v, _) as mval, length, index) ->
      match Arrays.find_opt mval (arrays st) with
      | None when TIDs.is_empty tids -> TIDs.empty (), st
      | current ->
        let a = match current with
          | None ->
            let length = match length with
              | Some length -> ValueDomain.SizeDomain.of_int length
              | None ->
                match List.find_map (fun length -> Queries.ID.to_int (ask.f (Queries.EvalInt length))) (known_lengths ask st v) with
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
        Slot.threads old, with_arrays (Arrays.add mval a (arrays st)) st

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
    | None -> v.vglob || ThreadEscape.has_escaped ask v

  (** Give up all handles in [v] which may overlap with [offset]. *)
  let poison_offset v offset st =
    let affected (v', offset') = CilType.Varinfo.equal v v' && not (disjoint_offsets offset offset') in
    let tids = Arrays.fold (fun mval a acc -> if affected mval then TIDs.join acc (array_threads a) else acc) (arrays st) (TIDs.empty ()) in
    let tids = Scalars.fold (fun mval tids acc -> if affected mval then TIDs.join acc tids else acc) (scalars st) tids in
    st
    |> with_arrays (Arrays.filter (fun mval _ -> not (affected mval)) (arrays st))
    |> with_scalars (Scalars.filter (fun mval _ -> not (affected mval)) (scalars st))
    |> add_lost tids

  let poison_var v st = poison_offset v `NoOffset st

  let expose_block v st =
    let block = match Blocks.find_opt v (blocks st) with
      | Some (typ, _) -> (typ, true)
      | None -> (`Top, true)
    in
    with_blocks (Blocks.add v block (blocks st)) (poison_var v st)

  let poison_all st =
    let blocks = Blocks.map (fun (typ, _) -> (typ, true)) (blocks st) in
    let lengths = Lengths.map (fun _ -> LengthExps.empty ()) (lengths st) in
    (Arrays.empty (), Scalars.empty (), (outstanding Fun.id st, UnsafeVars.top (), (lengths, blocks)))

  let transfer_copy ask destination source st =
    match destination, source with
    | Scalar x, Scalar y when Mval.Unit.equal x y -> st
    | Element (x, _, i), Element (y, _, j) when Mval.Unit.equal x y && Queries.must_be_equal ask i j -> st
    | _ when var_is_unsafe ask st (storage_root destination) ->
      st |> lose_slot ask source |> lose_slot ask destination
    | _ ->
      (* Both handles still exist in C, but only the destination owns the
         obligation. Reusing the source is safe, and joining a stale copy
         cannot discharge another instance with the same abstract ID. *)
      let live, st = replace_slot ask source (TIDs.empty ()) st in
      overwrite_slot ask destination live st

  (** Give up handles which are read by [exp] in an unsupported way.
      Taking the address of a handle is fine, as accesses through pointers are resolved, unless it is converted to an integer. *)
  let poison_exp_owners exp st =
    let st = ref st in
    let rec poison ~converted exp =
      match exp with
      | Lval (host, offset) ->
        begin match host with
          | Var v -> st := poison_offset v (unit_offset offset) !st
          | Mem pointer -> poison ~converted:false pointer
        end;
        poison_indices offset
      | AddrOf (host, offset)
      | StartOf (host, offset) ->
        begin match host with
          | Var v -> if converted then st := poison_var v !st
          | Mem pointer -> poison ~converted pointer
        end;
        poison_indices offset
      | CastE (_, typ, e) -> poison ~converted:(converted || Cil.isArithmeticType typ) e
      | UnOp (_, e, _)
      | Real e
      | Imag e -> poison ~converted e
      | BinOp (_, e1, e2, _) ->
        poison ~converted e1;
        poison ~converted e2
      | Question (e1, e2, e3, _) ->
        poison ~converted:false e1;
        poison ~converted e2;
        poison ~converted e3
      | Const _
      | SizeOf _
      | SizeOfE _
      | SizeOfStr _
      | AlignOf _
      | AlignOfE _
      | AddrOfLabel _ -> ()
    and poison_indices = function
      | NoOffset -> ()
      | Field (_, offset) -> poison_indices offset
      | Index (e, offset) ->
        poison ~converted:false e;
        poison_indices offset
    in
    poison ~converted:false exp;
    !st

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
      match strip_exact_casts ask rhs with
      | BinOp (MinusA, e, one, _) ->
        GobOption.exists (Z.equal Z.one) (Cil.getInteger one) && List.exists (equal_values ask e) (known_lengths ask st v)
      | _ -> false
    in
    let update (v, _) a =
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
          if Blocks.mem v (blocks st) then expose_block v st
          else if contains_handles v.vtype then add_unsafe_var v (poison_var v st)
          else st
        ) vars st

  let invalidate_addresses ask addresses st =
    if AD.is_top addresses then poison_all st
    else invalidate_vars ask (UnsafeVars.of_list (AD.to_var_may addresses)) st

  (** Give up everything which depends on the value of [lval], as it is overwritten by an unknown one. *)
  let invalidate_lval (ask: Queries.ask) lval st =
    if Arrays.is_empty (arrays st) && Scalars.is_empty (scalars st) && Lengths.is_empty (lengths st) then st
    else
      let overwrite_variable v st = invalidate_partition_variables ask (UnsafeVars.singleton v) st in
      match object_of_lval ask st lval with
      | Some (v, offset) as target ->
        let st = match Option.bind target (storage_of_object ask st) with
          | Some storage -> lose_slot ask storage st
          | None -> poison_offset v (unit_offset offset) st
        in
        begin match offset with
          | NoOffset -> overwrite_variable v st
          | _ -> st
        end
      | None ->
        let addresses = ask.f (Queries.MayPointTo (AddrOf lval)) in
        if AD.is_top addresses then poison_all st
        else List.fold_left (fun st v -> st |> poison_var v |> overwrite_variable v) st (AD.to_var_may addresses)

  (** Whether only the current thread and functions it calls directly with the address can access the target of [lval]. *)
  let is_private_lval (ask: Queries.ask) lval =
    let is_private v = not v.vglob && not (ThreadEscape.has_escaped ask v) in
    match lval with
    | Var v, _ -> is_private v
    | Mem _, _ ->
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
    match lval with
    | Var variable, NoOffset when can_partition_by ask variable ->
      let st = forget_lengths (CilType.Varinfo.equal variable) (poison_exp_owners rhs (poison_var variable st)) in
      if Arrays.is_empty (arrays st) then st else move_partition_pivots ask variable rhs st
    | _ ->
      match direct_storage ask st lval, storage_of_exp ask st rhs with
      | Some destination, Some source -> transfer_copy ask destination source st
      | _ -> invalidate_lval ask lval (poison_exp_owners rhs st)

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
    if Arrays.is_empty (arrays st) || Lengths.is_empty (lengths st) then st
    else
      let ask = Analyses.ask_of_man man in
      let bounds = List.filter (fun (e, _) -> Cil.isIntegralType (Cilfacade.typeOf e)) (lower_bounds exp tv) in
      let update (v, _) a =
        let lengths = known_lengths ask st v in
        List.fold_left (fun a (index, bound) ->
            if List.exists (equal_values ask bound) lengths then
              PoolArray.drop_covered_partition a (equal_values ask index)
            else a
          ) a bounds
      in
      with_arrays (Arrays.mapi update (arrays st)) st

  (* Only called for variable-length arrays. Each execution of the declaration
     creates a new array, so the handles in the previous one are gone. *)
  let vdecl man v =
    let st = man.local in
    if contains_handles v.vtype then
      let st = poison_var v st in
      match symbolic_length v with
      | Some length ->
        let exps = if trackable_length (Analyses.ask_of_man man) length then LengthExps.singleton length else LengthExps.empty () in
        with_lengths (Lengths.add v exps (lengths st)) st
      | None -> st
    else st

  (** The type [t] and number [n] of elements in an allocation of size [n * sizeof (t)], if [t] contains handles. *)
  let allocated_elements size =
    let element = function
      | SizeOf typ when contains_handles typ -> Some typ
      | SizeOfE e when contains_handles (Cilfacade.typeOf e) -> Some (Cilfacade.typeOf e)
      | _ -> None
    in
    match size with
    | BinOp (Mult, e1, e2, _) ->
      begin match element e1, element e2 with
        | _, Some typ -> Some (typ, e1)
        | Some typ, None -> Some (typ, e2)
        | None, None -> None
      end
    | _ -> Option.map (fun typ -> (typ, Cil.one)) (element size)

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
  let allocate_block man lval (typ, count) st =
    let ask = Analyses.ask_of_man man in
    match ask.f (Queries.AllocVar Heap) with
    | `Lifted v when Blocks.mem v (blocks st) && ask.f (Queries.IsMultiple v) -> expose_block v st
    | `Lifted v when not (ask.f (Queries.IsMultiple v)) ->
      let counts = List.filter (trackable_length ask) [count; strip_size_cast count] in
      poison_var v st
      |> with_blocks (Blocks.add v (`Lifted typ, not (is_private_lval ask lval)) (blocks st))
      |> with_lengths (Lengths.add v (LengthExps.of_list counts) (lengths st))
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
      begin match lval, allocated_elements size with
        | Some lval, Some elements -> allocate_block man lval elements st
        | _ -> st
      end
    | _, _ -> invalidate_arguments ask args (invalidate_result man.local)

  let is_local_of f v = List.exists (CilType.Varinfo.equal v) (f.sformals @ f.slocals)

  (* A callee's local index can partition a caller's array. Forget such
     pivots when the frame ends, and before reusing varinfos in recursion. *)
  let forget_frame ask f st =
    let locals = f.sformals @ f.slocals in
    (* Another instance of a variable-length array may have another length. *)
    let st = List.fold_left (fun st v ->
        if Lengths.mem v (lengths st) then with_lengths (Lengths.add v (LengthExps.empty ()) (lengths st)) st
        else st
      ) st locals
    in
    let st = List.fold_left (fun st v -> poison_var v st) st locals in
    if Arrays.is_empty (arrays st) then st
    else
      (* Keep lengths in terms of the parameters for [combine_env]. *)
      with_lengths (lengths st) (invalidate_partition_variables ask (UnsafeVars.of_list locals) st)

  let return man exp f =
    let ask = Analyses.ask_of_man man in
    if ThreadReturn.is_current ask then record_thread_exit man;
    let st = Option.fold ~none:man.local ~some:(fun exp -> expose_converted_blocks ask exp man.local) exp in
    forget_frame ask f st

  let sync man _ =
    let ask = Analyses.ask_of_man man in
    with_arrays (Arrays.map (normalize_array_bounds ask) (arrays man.local)) man.local

  (** Parameters of [f] with the corresponding arguments, and additional arguments. *)
  let rec match_arguments formals args =
    match formals, args with
    | formal :: formals, arg :: args ->
      let matched, additional = match_arguments formals args in
      (formal, arg) :: matched, additional
    | _, additional -> [], additional

  (* The callee can access the storage of its callers through pointers. The
     state is about the variables of all frames, so it can just be passed on
     and the effects of the callee are considered when analyzing it. *)
  let enter man lval fexp f args =
    let ask = Analyses.ask_of_man man in
    let matched, additional = match_arguments f.sformals args in
    let is_passed_handle (formal, arg) = is_thread_type formal.vtype && Option.is_some (storage_of_exp ask man.local arg) in
    let handles, others = List.partition is_passed_handle matched in
    let st = invalidate_arguments ask additional man.local in
    let st = List.fold_left (fun st (_, arg) -> st |> poison_exp_owners arg |> expose_converted_blocks ask arg) st others in
    (* Indices of the caller cannot be compared to ones of the callee, so forget partitions of the arrays it can access. *)
    let st =
      if Arrays.is_empty (arrays st) then st
      else
        let vdask = Queries.to_value_domain_ask ask in
        let reachable = List.filter_map (fun (_, arg) ->
            if Cil.isArithmeticType (Cilfacade.typeOf arg) then None else Some (ask.f (Queries.ReachableFrom arg))
          ) others
        in
        let is_reachable v = List.exists (fun ad -> AD.is_top ad || List.exists (CilType.Varinfo.equal v) (AD.to_var_may ad)) reachable in
        let forget (v, _) a =
          if is_reachable v then
            List.fold_left (fun a variable -> PoolArray.move_if_affected vdask a variable (fun _ -> None)) a (PoolArray.get_vars_in_e a)
          else a
        in
        with_arrays (Arrays.mapi forget (arrays st)) st
    in
    let passed_lengths v exps =
      let known = known_lengths ask st v in
      List.filter_map (fun (formal, arg) ->
          if Cil.isIntegralType formal.vtype && same_type formal.vtype (Cilfacade.typeOf arg) && List.exists (equal_values ask arg) known then
            Some (Lval (Var formal, NoOffset))
          else None
        ) others
    in
    let passed = Lengths.mapi (fun v exps -> LengthExps.of_list (passed_lengths v exps)) (lengths st) in
    let st = forget_lengths (is_local_of f) (forget_frame ask f st) in
    let st = with_lengths (Lengths.mapi (fun v exps -> LengthExps.meet exps (Lengths.find v passed)) (lengths st)) st in
    let st = List.fold_left (fun st (formal, arg) ->
        match storage_of_exp ask st arg with
        | Some source -> transfer_copy ask (Scalar (formal, `NoOffset)) source st
        | None -> poison_exp_owners arg st
      ) st handles
    in
    [man.local, st]

  (** Whether the parameter [v] of [f] always has the value of the argument. *)
  let is_unchanged_formal f v =
    let changed = ref v.vaddrof in
    let visitor = object
      inherit nopCilVisitor
      method! vinst = function
        | Set ((Var v', _), _, _, _)
        | Call (Some (Var v', _), _, _, _, _) when CilType.Varinfo.equal v v' ->
          changed := true;
          SkipChildren
        | _ -> SkipChildren
      method! vstmt s =
        begin match s.skind with
          | Asm _ -> changed := true
          | _ -> ()
        end;
        DoChildren
    end
    in
    if List.exists (CilType.Varinfo.equal v) f.sformals then (
      ignore (visitCilFunction visitor f);
      not !changed
    )
    else false

  (** Express lengths in terms of the parameters by the arguments instead. *)
  let combine_env man lval fexp f args fc au f_ask =
    let ask = Analyses.ask_of_man man in
    let matched, _ = match_arguments f.sformals args in
    let argument v =
      match List.find_opt (fun (formal, _) -> CilType.Varinfo.equal v formal) matched with
      | Some (formal, arg) when is_unchanged_formal f v
                             && same_type formal.vtype (Cilfacade.typeOf arg)
                             && trackable_length ask arg
                             && not (List.exists (fun v -> v.vaddrof) (Basetype.CilExp.get_vars arg)) (* may have been changed by callee *) ->
        Some arg
      | _ -> None
    in
    let rec substitute exp =
      match exp with
      | Const _ -> Some exp
      | Lval (Var v, NoOffset) when is_local_of f v -> argument v
      | Lval (Var v, NoOffset) -> Some exp
      | CastE (k, typ, e) -> Option.map (fun e -> CastE (k, typ, e)) (substitute e)
      | BinOp (op, e1, e2, typ) ->
        begin match substitute e1, substitute e2 with
          | Some e1, Some e2 -> Some (BinOp (op, e1, e2, typ))
          | _, _ -> None
        end
      | _ -> None
    in
    map_lengths (fun exps -> LengthExps.of_list (List.filter_map substitute (LengthExps.elements exps))) au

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
