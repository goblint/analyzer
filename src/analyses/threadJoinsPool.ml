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

    The supported storage is variables and allocated blocks (see below).
    A handle may be in a struct, and in an array
    indexed by constants or plain local scalars, but not in nested arrays or
    unions. Storage is identified by the variable and the fields leading to the
    handle, so writing to other fields does not affect it.

    For variable-length arrays, the length is only known symbolically, as the
    expression in the declaration. While the variables in it keep the value
    they had there, comparing an index with the same expression tells whether
    all elements have been covered.

    A length may also be in memory, e.g. in the field [pool->size]. Such an integer
    is identified by its variable (or allocated block) and the fields leading to it.
    It can be used if the current thread forgets it on its own writes, and no other
    thread ever writes to it (see below).

    Blocks allocated by [malloc (n * sizeof (t))], [calloc] or [alloca] are treated like
    variable-length arrays, if the abstract block stands for a single concrete
    one (see [ana.malloc.unique_address_count]) and its address has not been
    made available to unknown functions. {!ThreadEscape} does not consider
    allocated blocks, so whether other threads can access them is tracked here.

    If a thread is not unique, the abstract block stands for one concrete block per
    thread with this ID. As the state describes a single such thread, it can still
    track its own block. For this, no pointer may lead to the block of another
    one of these threads, so none of them may ever make its block accessible to
    other threads. This is collected flow-insensitively.

    Functions can create and join threads in the storage of their callers. The
    state is about the variables of all frames, and pointers are resolved using
    the points-to information of base. Therefore, the state is just passed to
    the callee and back. Only lengths have to be translated: a parameter whose
    argument is the length of an array is added as another expression for it,
    and lengths in terms of parameters are expressed by the arguments on
    return.

    Other threads may be able to access the storage, e.g. because each thread
    gets a pointer to its own struct, or because the pool is global. Handles
    are still tracked if the current thread is unique and no other thread ever
    writes to them. For this, all writes to memory which other threads can
    access are collected flow-insensitively, per variable and with the fields
    leading to them. So a thread may write a result next to its handle.
    The same is done for integers which are used as lengths.
    A write through an unknown pointer may write to any such memory. *)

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

(** Who may access an allocated block. *)
module Exposure =
struct
  let confined = 0 (** Only the current thread, and its address is only in local variables whose address is not taken. So it is not the target of an unknown pointer read from memory. *)
  let private_ = 1 (** Only the current thread. *)
  let shared = 2 (** Other threads, through pointers which base knows. *)
  let unknown = 3 (** Anything, e.g. because an unknown function got the address. *)

  include Lattice.Chain (struct
      let n () = 4
      let names = function
        | 0 -> "confined"
        | 1 -> "private"
        | 2 -> "shared"
        | _ -> "unknown"
    end)

  let is_private exposure = leq exposure private_
end

(** Allocated block for thread handles: type of its elements * who may access it.

    Handles in a block are only tracked while all of the following hold:
    - The abstract block stands for a single concrete one, at least among those the current thread can access, see [is_multiple]. Otherwise, writing a handle would not overwrite the previous one.
    - Its exposure is not unknown. Every transfer function which makes the address available elsewhere must call [share_var] or [expose_block].
    - It is accessed as an array of the type it has been allocated for.

    The lengths in {!Lengths} are upper bounds for the number of elements, in terms of the current values of their variables.
    Fewer elements are fine, as a length is only used to conclude that an index is past the end.
    If a negative [int] is converted to [size_t] for the allocation, it is assumed to fail, so there are no elements.

    Addresses which are read as integers through a pointer or union (e.g. [*(long * )&ids]) are not noticed. *)
module Block = Lattice.Prod (Lattice.Flat (CilType.Typ)) (Exposure)
module Blocks = MapDomain.PatriciaMapBot (Basetype.Variables) (Block)

(** Offsets which are written, with the writing thread. *)
module Writes = SetDomain.Make (Printable.Prod (Offset.Unit) (ThreadIdDomain.ThreadLifted))

module Spec =
struct
  include Analyses.IdentitySpec

  let name () = "threadJoinsPool"

  module Meta = Lattice.Prod3 (TIDs) (UnsafeVars) (Lattice.Prod (Lengths) (Blocks))
  (** Partitioned arrays * scalar handles * (lost obligations * unsafe roots * (lengths of variable-length arrays and allocated blocks * allocated blocks)). *)
  module D = Lattice.Prod3 (Arrays) (Scalars) (Meta)
  include Analyses.ValueContexts (D)

  (** Whether a thread has joined all of its children on exit, or writes to a variable. *)
  module G =
  struct
    include Lattice.Lift2 (BoolDomain.MustBool) (Writes)

    let writes = function
      | `Bot -> Writes.empty ()
      | `Lifted2 writes -> writes
      | _ -> failwith "threadJoinsPool.G.writes"
  end

  module V =
  struct
    include Printable.Either3 (ThreadIdDomain.Thread) (CilType.Varinfo) (Printable.Option (CilType.Varinfo) (struct let name = "unknown address" end))
    include StdV
    let name () = "threadJoinsPool"
    let thread tid = `Left tid
    let shared v = `Middle v (** Threads which make their instance of an allocated block accessible to other threads, as writes without offset. *)
    let written v = `Right (Some v) (** Writes to a variable which may be accessible to several threads. *)
    let written_unknown = `Right None (** Writes through unknown pointers. *)
    let executed f = `Right (Some f.svar) (** Threads executing a function, as writes without offset. *)
  end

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

  let rec contains_handles typ =
    ValueDomain.Compound.is_thread_type typ ||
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
    Cil.isIntegralType v.vtype && not (ValueDomain.Compound.is_thread_type v.vtype) && not (BaseUtil.is_volatile v) && not (BaseUtil.is_global ask v)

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

  (** Expressions which are at least the length of the variable-length array or allocated block [v], and only depend on local scalars. See also [is_length]. *)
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

  type storage =
    | Scalar of Mval.Unit.t
    | Element of Mval.Unit.t * Z.t option * exp (* storage with unit index, constant length, index *)

  let storage_mval = function
    | Scalar mval | Element (mval, _, _) -> mval

  (** Type of [v], where allocated blocks are considered to be arrays. *)
  let root_type st v =
    match Blocks.find_opt v (blocks st) with
    | Some (`Lifted typ, _) -> Some (TArray (typ, None, []))
    | Some _ -> None
    | None -> Some v.vtype

  (** Whether writing to one of the offsets into the same object cannot change the other one. *)
  let rec disjoint_offsets (o1: Offset.Unit.t) (o2: Offset.Unit.t) =
    match o1, o2 with
    | `Field (f1, o1), `Field (f2, o2) when CilType.Fieldinfo.equal f1 f2 -> disjoint_offsets o1 o2
    | `Field (f1, _), `Field (f2, _) -> f1.fcomp.cstruct && CilType.Compinfo.equal f1.fcomp f2.fcomp
    | `Index (_, o1), `Index (_, o2) -> disjoint_offsets o1 o2
    | _, _ -> false

  (** Offset for comparing accesses to integers which are used in lengths.
      There may be an index for the first element of an allocated block or not, and another index may be used to access the same integer. *)
  let length_offset (ask: Queries.ask) v (offset: Offset.Unit.t): Offset.Unit.t =
    match offset with
    | `Index ((), offset) when ask.f (Queries.IsAllocVar v) -> offset
    | _ -> offset

  (** The integer accessed by [lval] as variable and fields, if it is known exactly and may be used in a length.
      For allocated blocks, it is in the first element. *)
  let length_object (ask: Queries.ask) lval =
    let rec only_fields = function
      | NoOffset -> true
      | Field (f, offset) -> Option.is_none f.fbitfield && only_fields offset
      | Index _ -> false
    in
    let rec fields_of_offs typ (offset: ValueDomain.Offs.t) =
      match offset with
      | `NoOffset -> Some (NoOffset, typ)
      | `Field (f, offset) -> Option.map (fun (offset, typ) -> (Field (f, offset), typ)) (fields_of_offs f.ftype offset)
      | `Index _ -> None
    in
    let is_zero i = GobOption.exists (Z.equal Z.zero) (ValueDomain.IndexDomain.to_int i) in
    let target () = match lval with
      | Var v, offset -> Some (v, offset)
      | Mem pointer, offset ->
        let addresses = ask.f (Queries.MayPointTo pointer) in
        if AD.is_top addresses then None
        else
          (* As in [pointed_object], dereferencing a null pointer is undefined. *)
          match AD.elements (AD.remove NullPtr addresses) with
          | [Addr (v, pointed)] ->
            let is_alloc = ask.f (Queries.IsAllocVar v) in
            let pointed = match pointed with
              | `Index (i, pointed) when is_alloc && is_zero i -> pointed
              | _ -> pointed
            in
            begin match fields_of_offs v.vtype pointed with
              | Some (NoOffset, _) when is_alloc -> Some (v, offset) (* the type of an allocated block is not reliable *)
              | Some (pointed, typ) when same_type typ (Cilfacade.typeOfLval (Mem pointer, NoOffset)) -> Some (v, Cil.addOffset offset pointed)
              | _ -> None
            end
          | _ -> None
    in
    let is_supported (v, offset) =
      let typ = Cilfacade.typeOfLval lval in
      Cil.isIntegralType typ && not (ValueDomain.Compound.is_thread_type typ)
      && not (Cil.hasAttribute "volatile" (Cil.typeAttrs typ)) && not (BaseUtil.is_volatile v)
      && only_fields offset
      && (match Cil.unrollType v.vtype with TArray _ -> false | _ -> true)
      && not (ask.f (Queries.IsMultiple v))
    in
    match target () with
    | Some target when is_supported target -> Some target
    | _
    | exception Cilfacade.TypeOfError _ -> None

  (** Express a length such that it only consists of local scalars and of integers in memory, which are identified by variable and fields.
      The type of an allocated block need not match the fields, so do not evaluate the result. *)
  let rec canonical_length ask length =
    match length with
    | Const _ -> Some length
    | Lval (Var v, NoOffset) when can_partition_by ask v -> Some length
    | Lval lval -> Option.map (fun (v, offset) -> Lval (Var v, offset)) (length_object ask lval)
    | CastE (kind, typ, e) when Cil.isIntegralType typ -> Option.map (fun e -> CastE (kind, typ, e)) (canonical_length ask e)
    | BinOp ((PlusA | MinusA | Mult as op), e1, e2, typ) ->
      begin match canonical_length ask e1, canonical_length ask e2 with
        | Some e1, Some e2 -> Some (BinOp (op, e1, e2, typ))
        | _, _ -> None
      end
    | _ -> None

  let rec for_all_length_objects f length =
    match length with
    | Lval (Var v, offset) -> f v offset
    | CastE (_, _, e) -> for_all_length_objects f e
    | BinOp (_, e1, e2, _) -> for_all_length_objects f e1 && for_all_length_objects f e2
    | _ -> true

  (** Forget lengths in terms of integers at [offset] of [v], as they are overwritten. *)
  let forget_written_lengths ask v offset st =
    let offset = length_offset ask v offset in
    let unaffected v' offset' = not (CilType.Varinfo.equal v v') || disjoint_offsets offset (Offset.Unit.of_cil offset') in
    map_lengths (LengthExps.filter (for_all_length_objects unaffected)) st

  (** Base has no index for the first element of an allocated block. *)
  let normalize_offset st v (offset: Offset.Unit.t): Offset.Unit.t =
    match offset with
    | `Field _ when Blocks.mem v (blocks st) -> `Index ((), offset)
    | _ -> offset

  (** Offset for [offset] of [v] from base, which may be written.
      Base just appends indices in pointer arithmetic, so a pointer may have left the part of [v] it originally pointed to.
      E.g. for [container_of], it could be [.arg[-8].id]. In this case, all of [v] is considered to be written. *)
  let written_offset (ask: Queries.ask) v (offset: ValueDomain.Offs.t): Offset.Unit.t =
    (* For allocated blocks, base only has a type for the elements, and it may change. So only check from the first field on. *)
    let rec is_within typ (offset: ValueDomain.Offs.t) =
      match offset, typ with
      | `NoOffset, _ -> true
      | `Field (f, o), None -> is_within (Some (Cil.unrollType f.ftype)) o
      | `Field (f, o), Some (TComp (comp, _)) -> CilType.Compinfo.equal f.fcomp comp && is_within (Some (Cil.unrollType f.ftype)) o
      | `Index (_, o), None -> is_within None o
      | `Index (i, o), Some (TArray (element, length, _)) ->
        let in_bounds i = Z.sign i >= 0 && GobOption.for_all (Z.lt i) (constant_length length) in
        GobOption.for_all in_bounds (ValueDomain.IndexDomain.to_int i) && is_within (Some (Cil.unrollType element)) o
      | _, _ -> false
    in
    let typ = if ask.f (Queries.IsAllocVar v) then None else Some (Cil.unrollType v.vtype) in
    if is_within typ offset then Offset.Unit.of_offs offset else `NoOffset

  (** Whether [v] may stand for several objects which the current thread can access.
      A private block which each thread allocates once is the one of the current thread.
      Blocks which other threads with the same ID may have made accessible are not private, see [sync]. *)
  let is_multiple (ask: Queries.ask) st v =
    ask.f (Queries.IsMultiple v) &&
    match Blocks.find_opt v (blocks st) with
    | Some (_, exposure) when Exposure.is_private exposure -> not (ask.f (Queries.IsUniqueInThread v))
    | _ -> true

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
      | [Addr (v, offset)] when not (is_multiple ask st v) ->
        let offset = match offset with
          | `Field _ when Blocks.mem v (blocks st) -> `Index (ValueDomain.IndexDomain.of_int Z.zero, offset) (* see [normalize_offset] *)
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
      | _, NoOffset when ValueDomain.Compound.is_thread_type typ -> Some None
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
    | Some (Some (length, index)) -> Some (Element ((v, Offset.Unit.of_cil offset), length, index))
    | Some None -> Some (Scalar (v, Offset.Unit.of_cil offset))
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

  (** Whether other threads cannot access [v]. *)
  let is_private (ask: Queries.ask) st v =
    match Blocks.find_opt v (blocks st) with
    | Some (_, exposure) -> Exposure.is_private exposure
    | None -> not (BaseUtil.is_global ask v)

  let record_write man var offset =
    man.sideg var (`Lifted2 (Writes.singleton (offset, man.ask Queries.CurrentThreadId)))

  (** Whether [v] stands for one block per thread with the ID of the allocating one. *)
  let is_unique_per_instance (ask: Queries.ask) v =
    ask.f (Queries.IsMultiple v) && ask.f (Queries.IsUniqueInThread v)

  (** Other threads with the same ID must not track their instance of [v] either. *)
  let record_shared man v =
    if is_unique_per_instance (Analyses.ask_of_man man) v then record_write man (V.shared v) `NoOffset

  let record_shared_blocks man st =
    Blocks.iter (fun v (_, exposure) ->
        if not (Exposure.is_private exposure) then record_shared man v
      ) (blocks st)

  (** For writes which are not reported as [Events.Access]. *)
  let record_unknown_write man =
    if ThreadFlag.has_ever_been_multi (Analyses.ask_of_man man) then record_write man V.written_unknown `NoOffset

  (** Whether no thread but the current one ever writes to [offset] of [v].
      This is flow-insensitive, so it also holds for threads which are created later. *)
  let is_only_writer ?normalize man st (v, offset) =
    let normalize = Option.value normalize ~default:(normalize_offset st v) in
    match man.ask Queries.CurrentThreadId with
    | `Lifted tid when TID.is_unique tid ->
      let by_current (_, writer) = ThreadIdDomain.ThreadLifted.equal writer (`Lifted tid) in
      let harmless (written, _ as write) = by_current write || disjoint_offsets offset (normalize written) in
      let all p var = Writes.for_all p (G.writes (man.global var)) in
      all by_current V.written_unknown
      && all harmless (V.written v)
      && (
        (* There may be several instances of a local variable, if several threads execute its function. *)
        v.vglob ||
        match Option.map (fun f -> Writes.elements (G.writes (man.global (V.executed f)))) (Cilfacade.find_scope_fundec v) with
        | Some [(_, `Lifted executor)] -> TID.is_unique executor
        | _ -> false
      )
    | _ -> false

  (** Whether [exp] is known to be at least the length of the variable-length array or allocated block [v].
      Integers in memory can only be used if no other thread may change them. The current thread forgets them on writes, see [forget_written_lengths]. *)
  let is_length man st v exp =
    let ask = Analyses.ask_of_man man in
    let is_unchanged v offset =
      (match offset with NoOffset -> can_partition_by ask v | _ -> false)
      || is_private ask st v || is_only_writer ~normalize:(length_offset ask v) man st (v, Offset.Unit.of_cil offset)
    in
    List.exists (equal_values ask exp) (known_lengths ask st v) ||
    match Lengths.find_opt v (lengths st) with
    | Some exps when not (LengthExps.is_bot exps) && not (LengthExps.is_empty exps) ->
      begin match canonical_length ask (strip_exact_casts ask exp) with
        | Some exp -> LengthExps.mem exp exps && for_all_length_objects is_unchanged exp
        | None -> false
      end
    | _ -> false

  (** Expressions for a length of [count]. *)
  let length_exps ask count =
    LengthExps.of_list (List.filter_map (canonical_length ask) [count; strip_exact_casts ask count])

  (** Forget lengths in terms of integers which are accessible to unknown functions. *)
  let forget_accessible_lengths ask st =
    map_lengths (LengthExps.filter (for_all_length_objects (fun v _ -> is_private ask st v))) st

  (** Whether handles must not be tracked in [storage]. *)
  let is_unsafe man st storage =
    let ask = Analyses.ask_of_man man in
    let (v, _) as mval = storage_mval storage in
    UnsafeVars.is_top (unsafe st)
    || UnsafeVars.mem v (unsafe st)
    || is_multiple ask st v
    || GobOption.exists (fun (_, exposure) -> exposure = Exposure.unknown) (Blocks.find_opt v (blocks st))
    || not (is_private ask st v || is_only_writer man st mval)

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
    let typ = BatOption.map_default fst `Top (Blocks.find_opt v (blocks st)) in
    with_blocks (Blocks.add v (typ, Exposure.unknown) (blocks st)) (poison_var v st)

  (** Give up handles in [v] which another thread may change, as [v] becomes accessible to other threads. *)
  let share_var man v st =
    let st = match Blocks.find_opt v (blocks st) with
      | Some (typ, exposure) -> with_blocks (Blocks.add v (typ, Exposure.join exposure Exposure.shared) (blocks st)) st
      | None -> st
    in
    let share ((v', offset) as mval) st =
      if CilType.Varinfo.equal v v' && not (is_only_writer man st mval) then poison_offset v offset st else st
    in
    st
    |> Arrays.fold (fun mval _ -> share mval) (arrays st)
    |> Scalars.fold (fun mval _ -> share mval) (scalars st)

  let poison_all st =
    let blocks = Blocks.map (fun (typ, _) -> (typ, Exposure.unknown)) (blocks st) in
    let lengths = Lengths.map (fun _ -> LengthExps.empty ()) (lengths st) in
    (Arrays.empty (), Scalars.empty (), (outstanding Fun.id st, UnsafeVars.top (), (lengths, blocks)))

  let transfer_copy man destination source st =
    let ask = Analyses.ask_of_man man in
    match destination, source with
    | Scalar x, Scalar y when Mval.Unit.equal x y -> st
    | Element (x, _, i), Element (y, _, j) when Mval.Unit.equal x y && Queries.must_be_equal ask i j -> st
    | _ when is_unsafe man st destination ->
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
          | Var v -> st := poison_offset v (Offset.Unit.of_cil offset) !st
          | Mem pointer -> poison ~converted:false pointer
        end;
        poison_indices offset
      | AddrOf (host, offset)
      | StartOf (host, offset) ->
        begin match host with
          | Var v ->
            (* Base does not know what the integer points to, so the variable cannot be tracked from now on. *)
            if converted && contains_handles v.vtype then st := add_unsafe_var v (poison_var v !st)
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

  let move_partition_pivots man variable rhs st =
    let ask = Analyses.ask_of_man man in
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
        GobOption.exists (Z.equal Z.one) (Cil.getInteger one) && is_length man st v e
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

  (** Forget everything in terms of the values of [variables]. If they are not [written], this is because other threads may access them from now on.
      For globals and allocated blocks, this is considered by [is_length]. *)
  let invalidate_partition_variables ?(written=true) (ask: Queries.ask) variables st =
    let st = forget_lengths (fun v -> UnsafeVars.mem v variables && (written || not v.vglob)) st in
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
      let st = invalidate_partition_variables ~written:false ask vars st in
      UnsafeVars.fold (fun v st ->
          if Blocks.mem v (blocks st) then expose_block v st
          else if contains_handles v.vtype then add_unsafe_var v (poison_var v st)
          else st
        ) vars st

  let invalidate_addresses ask addresses st =
    if AD.is_top addresses then poison_all st
    else
      List.fold_left (fun st (v, offset) -> forget_written_lengths ask v (written_offset ask v offset) st) st (AD.to_mval addresses)
      |> invalidate_vars ask (UnsafeVars.of_list (AD.to_var_may addresses))

  (** Give up everything which depends on values in memory, as any of them may be overwritten.
      In contrast to {!poison_all}, nothing becomes accessible by this, so handles which are stored later can still be tracked. *)
  let overwrite_unknown (ask: Queries.ask) st =
    let lost = outstanding Fun.id st in
    let has_no_address v _ = not v.vglob && not v.vaddrof && not (ask.f (Queries.IsAllocVar v)) in
    st
    |> with_arrays (Arrays.empty ())
    |> with_scalars (Scalars.empty ())
    |> add_lost lost
    |> map_lengths (LengthExps.filter (for_all_length_objects has_no_address))

  (** Give up everything which depends on the values at [addresses], as they are overwritten by unknown ones. *)
  let overwrite_addresses ask addresses st =
    if AD.is_top addresses then overwrite_unknown ask st
    else
      AD.fold (fun addr st ->
          match addr with
          | Addr (v, offset) ->
            let offset = written_offset ask v offset in
            let st = forget_written_lengths ask v offset (poison_offset v (normalize_offset st v offset) st) in
            begin match offset with
              | `NoOffset -> invalidate_partition_variables ask (UnsafeVars.singleton v) st
              | _ -> st
            end
          | NullPtr
          | UnknownPtr
          | StrPtr _ -> st
        ) addresses st

  (** Give up everything which depends on the value of [lval], as it is overwritten by an unknown one. *)
  let invalidate_lval (ask: Queries.ask) lval st =
    if Arrays.is_empty (arrays st) && Scalars.is_empty (scalars st) && Lengths.is_empty (lengths st) then st
    else
      match object_of_lval ask st lval with
      | Some (v, offset) as target ->
        let st = match Option.bind target (storage_of_object ask st) with
          | Some storage -> lose_slot ask storage st
          | None -> poison_offset v (Offset.Unit.of_cil offset) st
        in
        let st = forget_written_lengths ask v (Offset.Unit.of_cil offset) st in
        begin match offset with
          | NoOffset -> invalidate_partition_variables ask (UnsafeVars.singleton v) st
          | _ -> st
        end
      | None -> overwrite_addresses ask (ask.f (Queries.MayPointTo (AddrOf lval))) st

  (** Whether other threads cannot access the target of [lval]. *)
  let is_private_lval (ask: Queries.ask) st lval =
    match lval with
    | Var v, _ -> is_private ask st v
    | Mem _, _ ->
      let addresses = ask.f (Queries.MayPointTo (AddrOf lval)) in
      not (AD.is_top addresses) && List.for_all (is_private ask st) (AD.to_var_may addresses)

  (** Tracked blocks which are reachable from [exp]. *)
  let reachable_blocks (ask: Queries.ask) exp st =
    let addresses = ask.f (Queries.ReachableFrom exp) in
    let known = List.filter (fun v -> Blocks.mem v (blocks st)) (AD.to_var_may addresses) in
    if AD.is_top addresses then
      Blocks.fold (fun v (_, exposure) acc -> if exposure = Exposure.confined then acc else v :: acc) (blocks st) known
    else known

  let expose_reachable_blocks ask exp st =
    List.fold_left (fun st v -> expose_block v st) st (reachable_blocks ask exp st)

  (** The address of blocks reachable from [exp] is stored in [lval], see [Exposure.confined]. *)
  let store_addresses ask lval exp st =
    match lval with
    | Var v, NoOffset when not v.vglob && not v.vaddrof -> st
    | _ when Blocks.is_empty (blocks st) || Cil.isArithmeticType (Cilfacade.typeOf exp) -> st
    | _ ->
      let unconfine st v =
        match Blocks.find_opt v (blocks st) with
        | Some (typ, exposure) -> with_blocks (Blocks.add v (typ, Exposure.join exposure Exposure.private_) (blocks st)) st
        | None -> st
      in
      List.fold_left unconfine st (AD.to_var_may (ask.Queries.f (Queries.ReachableFrom exp)))

  (** Share blocks which are reachable from [exp]. Local variables are handled by {!ThreadEscape}. *)
  let share_reachable_blocks man (ask: Queries.ask) exp st =
    List.fold_left (fun st v -> share_var man v st) st (reachable_blocks ask exp st)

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

  (** Share blocks whose address is made available to other threads by assigning [rhs] to [lval]. *)
  let share_assigned_blocks man lval rhs st =
    let ask = Analyses.ask_of_man man in
    if Blocks.is_empty (blocks st) then st
    else
      let st = store_addresses ask lval rhs (expose_converted_blocks ask rhs st) in
      if Cil.isArithmeticType (Cilfacade.typeOf rhs) || is_private_lval ask st lval then st
      else share_reachable_blocks man ask rhs st

  let is_unknown_target (ask: Queries.ask) = function
    | Var _, _ -> false
    | Mem _, _ as lval -> AD.is_top (ask.f (Queries.MayPointTo (AddrOf lval)))

  (** Give up storage whose address is written to an unknown location, as {!ThreadEscape} ignores this.
      Unknown pointers in [exp] are ignored, as the location then has the same effects as the pointer they are copied from. *)
  let leak_to_unknown_target ask lval ?(exp_ask=ask) exp st =
    if is_unknown_target ask lval && not (Cil.isArithmeticType (Cilfacade.typeOf exp)) then
      invalidate_addresses ask (AD.remove UnknownPtr (exp_ask.Queries.f (Queries.ReachableFrom exp))) st
    else st

  (** After assigning a length to an integer, the integer is also known to be the length. *)
  let assign_lengths man lval rhs st =
    let ask = Analyses.ask_of_man man in
    if Lengths.is_empty (lengths man.local) || Cil.isConstant rhs
       || not (Cil.isIntegralType (Cilfacade.typeOf rhs)) || not (same_type (Cilfacade.typeOfLval lval) (Cilfacade.typeOf rhs)) then st
    else
      match canonical_length ask (Lval lval) with
      | None -> st
      | Some exp ->
        let add v exps = if is_length man man.local v rhs then LengthExps.add exp exps else exps in
        with_lengths (Lengths.mapi add (lengths st)) st

  let assign man lval rhs =
    let ask = Analyses.ask_of_man man in
    let st = leak_to_unknown_target ask lval rhs (share_assigned_blocks man lval rhs man.local) in
    assign_lengths man lval rhs @@
    match lval with
    | Var variable, NoOffset when can_partition_by ask variable ->
      let st = forget_lengths (CilType.Varinfo.equal variable) (poison_exp_owners rhs (poison_var variable st)) in
      if Arrays.is_empty (arrays st) then st else move_partition_pivots man variable rhs st
    | _ ->
      match direct_storage ask st lval, storage_of_exp ask st rhs with
      | Some destination, Some source -> transfer_copy man destination source st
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
      (* [exp] may be from [Events.SplitBranch] and contain allocated blocks, whose types need not match their offsets. *)
      let is_integral e =
        match Cilfacade.typeOf e with
        | typ -> Cil.isIntegralType typ
        | exception Cilfacade.TypeOfError _ -> false
      in
      let bounds = List.filter (fun (e, _) -> is_integral e) (lower_bounds exp tv) in
      let update (v, _) a =
        List.fold_left (fun a (index, bound) ->
            if is_length man st v bound then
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
        with_lengths (Lengths.add v (length_exps (Analyses.ask_of_man man) length) (lengths st)) st
      | None -> st
    else st

  (** The type [t] and number [n] of elements in an allocation of size [n * sizeof (t)], if [t] contains handles. *)
  let allocated_elements allocation =
    let element = function
      | SizeOf typ when contains_handles typ -> Some typ
      | SizeOfE e when contains_handles (Cilfacade.typeOf e) -> Some (Cilfacade.typeOf e)
      | _ -> None
    in
    let elements e1 e2 =
      match element e1, element e2 with
      | _, Some typ -> Some (typ, e1)
      | Some typ, None -> Some (typ, e2)
      | None, None -> None
    in
    match (allocation: LibraryDesc.special) with
    | Malloc (BinOp (Mult, e1, e2, _))
    | Alloca (BinOp (Mult, e1, e2, _)) -> elements e1 e2
    | Malloc size
    | Alloca size -> Option.map (fun typ -> (typ, Cil.one)) (element size)
    | Calloc {count; size} -> elements count size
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
  let allocate_block man location lval (typ, count) st =
    let ask = Analyses.ask_of_man man in
    match ask.f (Queries.AllocVar location) with
    | `Lifted v when Blocks.mem v (blocks st) && ask.f (Queries.IsMultiple v) -> expose_block v st
    | `Lifted v when not (ask.f (Queries.IsMultiple v)) || ask.f (Queries.IsUniqueInThread v) ->
      let exposure =
        if is_unknown_target ask lval then Exposure.unknown
        else if is_private_lval ask st lval then
          match lval with
          | Var v, NoOffset when not v.vaddrof -> Exposure.confined
          | _ -> Exposure.private_
        else Exposure.shared
      in
      let counts = LengthExps.union (length_exps ask count) (length_exps ask (strip_size_cast count)) in
      poison_var v st
      |> with_blocks (Blocks.add v (`Lifted typ, exposure) (blocks st))
      |> with_lengths (Lengths.add v counts (lengths st))
      |> invalidate_lval ask lval (* may overwrite an integer in [count] *)
    | _ -> st

  (** Allocation of a block whose handles are not tracked. Then it is also not tracked who can access it. *)
  let allocate_untracked_block man location =
    match man.ask (Queries.AllocVar location) with
    | `Lifted v -> record_shared man v
    | `Bot
    | `Top -> ()

  let store_spawned man ~multiple lval tid st =
    let ask = Analyses.ask_of_man man in
    let tids = TIDs.singleton tid in
    match Option.bind lval (direct_storage ask st) with
    | Some storage when not multiple && not (is_unsafe man st storage) ->
      overwrite_slot ask storage tids st
    | _ ->
      (* The create still writes through its first argument even when we
         cannot track the new handle. Invalidate previous owners as well. *)
      let st = match lval with Some lv -> invalidate_lval ask lv st | None -> st in
      add_lost tids st

  let threadspawn man ~multiple lval f args fman =
    match fman.ask Queries.CurrentThreadId with
    | `Lifted tid -> store_spawned man ~multiple lval tid man.local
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
        (* The slot is only known to contain [live] if no other write to it was missed, so [evaluated] may contain additional or unknown threads.
           E.g. base may include the initial value if the handle is accessible to other threads.
           But [live] must be contained, because mutex-meet-tid privatizations only merge the writes of threads in [evaluated],
           see {!CommonPriv.PerMutexTidCommon.join_thread_summaries}. *)
        if TIDs.leq live evaluated then st
        else add_lost live st

  let invalidate_reachable ?(ignore_unknown=false) (ask: Queries.ask) args st =
    List.fold_left (fun st arg ->
        if Cil.isArithmeticType (Cilfacade.typeOf arg) then st
        else (* pointers, but also structs containing them *)
          let addresses = ask.f (Queries.ReachableFrom arg) in
          invalidate_addresses ask (if ignore_unknown then AD.remove UnknownPtr addresses else addresses) st
      ) st args

  (** Whether [exp] is a stream from [stdio.h]. *)
  let is_stream exp =
    match Cilfacade.typeOf (Cil.stripCasts exp) with
    | TPtr (TNamed ({tname = "FILE"; _}, _), _) -> true
    | typ ->
      match Cil.unrollType typ with
      | TPtr (typ, _) ->
        begin match Cil.unrollType typ with
          | TComp ({cname = "_IO_FILE" | "__sFILE"; _}, _) -> true
          | _ -> false
        end
      | _ -> false

  (** For [args] into which the result of a library function may point.
      An unknown pointer in them is ignored: the result is unknown as well, and has the same effects as a copy of the pointer.
      E.g. writing through it gives up everything at that point. *)
  let invalidate_returned man lval args st =
    let ask = Analyses.ask_of_man man in
    List.fold_left (fun st arg ->
        if Cil.isArithmeticType (Cilfacade.typeOf arg) then st
        else
          let st = invalidate_addresses ask (AD.remove UnknownPtr (ask.f (Queries.ReachableFrom arg))) st in
          if is_private_lval ask st lval then st else share_reachable_blocks man ask arg st
      ) st args

  let invalidate_all_arguments ask args st =
    let st = List.fold_left (fun st exp -> poison_exp_owners exp st) st args in
    let st = List.fold_left (fun st exp -> expose_converted_blocks ask exp st) st args in
    invalidate_reachable ask args st

  (** Effects of a library function on its arguments and globals, according to its specification. *)
  let invalidate_by_library_function man (desc: LibraryDesc.t) lval args st =
    let ask = Analyses.ask_of_man man in
    let st = List.fold_left (fun st exp -> st |> poison_exp_owners exp |> expose_converted_blocks ask exp) st args in
    let find kind deep = LibraryDesc.Accesses.find desc.accs ~kind ~deep args in
    let st = List.fold_left (fun st exp ->
        if Cil.isPointerType (Cilfacade.typeOf exp) then overwrite_addresses ask (ask.f (Queries.MayPointTo exp)) st
        else st
      ) st (find Write false)
    in
    let find_all kind = find kind false @ find kind true in
    (* Another thread may get an address in a way base does not know, e.g. from a pipe or as the result of [strchr]. *)
    let may_contain_address exp =
      match Cil.unrollType (Cilfacade.typeOf (Cil.stripCasts exp)) with
      | TPtr (typ, _) | TArray (typ, _, _) -> not (Cil.isArithmeticType typ)
      | _ -> true
    in
    let kept =
      if find_all Spawn <> [] then args
      else List.filter may_contain_address (find_all Read)
    in
    (* Streams are managed by the library and only lead to other memory of the program by [setvbuf], see [special]. Base does not know where they point to.
       Freeing a handle does not join its thread, and memory cannot be used after it is freed. So nothing is missed if the freed pointer is unknown. *)
    let streams, others = List.partition is_stream (find Write true @ kept) in
    let st = invalidate_reachable ask others st in
    let st = invalidate_reachable ~ignore_unknown:true ask (streams @ find_all Free) st in
    let st = match lval with
      | Some lval when not (Cil.isArithmeticType (Cilfacade.typeOfLval lval)) -> invalidate_returned man lval args st
      | _ -> st
    in
    if List.mem LibraryDesc.InvalidateGlobals desc.attrs then (
      record_unknown_write man;
      (* Everything which is not private may be reachable from globals. *)
      let forget ((v, offset): Mval.Unit.t) st = if is_private ask st v then st else poison_offset v offset st in
      st
      |> Arrays.fold (fun mval _ -> forget mval) (arrays st)
      |> Scalars.fold (fun mval _ -> forget mval) (scalars st)
      |> forget_accessible_lengths ask
    )
    else st

  (** The argument of a created thread makes everything reachable from it accessible to that thread.
      What the thread does with it is considered when analyzing the thread, see [event]. *)
  let share_with_thread man arg st =
    let ask = Analyses.ask_of_man man in
    let st = expose_converted_blocks ask arg st in
    if Cil.isArithmeticType (Cilfacade.typeOf (Cil.stripCasts arg)) then st
    else
      let addresses = ask.f (Queries.ReachableFrom arg) in
      match AD.to_var_may addresses with
      | [] when AD.is_top addresses -> poison_all st
      | vars ->
        let st = invalidate_partition_variables ~written:false ask (UnsafeVars.of_list vars) st in
        List.fold_left (fun st v -> share_var man v st) st vars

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
    match man.global (V.thread tid) with
    | `Lifted1 true -> not (man.ask (Queries.MayBeCancelled tid)) (* may terminate before joining its children *)
    | `Lifted1 false
    | `Bot
    | `Top -> false
    | `Lifted2 _ -> failwith "threadJoinsPool.tid_exited_cleanly"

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
    | `Lifted tid -> man.sideg (V.thread tid) (`Lifted1 (all_created_joined_cleanly man))
    | `Bot
    | `Top -> ()

  let lose_detached_owner (ask: Queries.ask) id st =
    let st = add_lost (ask.f (Queries.EvalThread id)) st in
    match storage_of_exp ask st id with
    | Some owner -> lose_slot ask owner st
    | None -> poison_exp_owners id st

  (** The block which is freed by [free pointer], if it is known exactly. *)
  let freed_block (ask: Queries.ask) st pointer =
    let addresses = ask.f (Queries.MayPointTo pointer) in
    if AD.is_top addresses then None
    else
      match AD.elements (AD.remove NullPtr addresses) with
      | [Addr (v, _)] when Blocks.mem v (blocks st) -> Some v
      | _ -> None

  (** The current thread returns [exp], which another thread may get from [pthread_join]. *)
  let return_from_thread man exp =
    record_thread_exit man;
    let ask = Analyses.ask_of_man man in
    let st = share_reachable_blocks man ask exp (expose_converted_blocks ask exp man.local) in
    record_shared_blocks man st;
    st

  let special man lval f args =
    let ask = Analyses.ask_of_man man in
    let desc = LibraryFunctions.find f in
    let invalidate_result st = match lval with Some lval -> invalidate_lval ask lval st | None -> st in
    let invalidate_arguments st = invalidate_by_library_function man desc lval args st in
    match desc.special args, f.vname with
    | ThreadJoin {thread = id; ret_var}, _ ->
      let st = join_direct ask id man.local in
      let result = ask.f (Queries.MayPointTo ret_var) in
      (* Only the result itself is written, not what its (possibly uninitialized) old value points to. *)
      let st = overwrite_addresses ask result st in
      invalidate_result st
    | ThreadCreate {arg; _}, _ ->
      let st = if created_with_nondefault_attributes ask args then add_lost (TIDs.top ()) man.local else man.local in
      invalidate_result (share_with_thread man arg st)
    | ThreadExit {ret_val}, _ ->
      return_from_thread man ret_val
    | _, "pthread_detach" ->
      let st = begin match args with
        | id :: _ -> lose_detached_owner ask id man.local
        | [] -> add_lost (TIDs.top ()) man.local
      end in
      invalidate_result st
    | _, "pthread_cancel" ->
      (* The thread remains joinable, so its owner keeps the obligation. See [tid_exited_cleanly]. *)
      invalidate_result man.local
    | (Malloc _ | Calloc _ | Alloca _ as allocation), _ ->
      let location: Queries.AllocationLocation.t = match allocation with Alloca _ -> Stack | _ -> Heap in
      let st = invalidate_arguments (invalidate_result man.local) in
      begin match lval, allocated_elements allocation with
        | Some lval, Some elements -> allocate_block man location lval elements st
        | Some _, None -> allocate_untracked_block man location; st
        | None, _ -> st
      end
    | Realloc _, _ ->
      allocate_untracked_block man Heap;
      invalidate_arguments (invalidate_result man.local)
    | Free pointer, _ ->
      begin match freed_block ask man.local pointer with
        | Some v ->
          (* Nothing gets the address, and what the block points to is not freed. *)
          let st = forget_written_lengths ask v `NoOffset (poison_var v (poison_exp_owners pointer man.local)) in
          with_blocks (Blocks.remove v (blocks st)) st
        | None -> invalidate_arguments (invalidate_result man.local)
      end
    | Globalize _, _
    | _, ("setbuf" | "setvbuf") -> invalidate_all_arguments ask (List.filter (fun arg -> not (is_stream arg)) args) (invalidate_result man.local)
    | _, _ -> invalidate_arguments (invalidate_result man.local)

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
    let is_thread_return = ThreadReturn.is_current ask in
    let st = match exp with
      | Some exp when is_thread_return -> return_from_thread man exp
      | Some exp -> expose_converted_blocks ask exp man.local
      | None ->
        if is_thread_return then record_thread_exit man;
        man.local
    in
    forget_frame ask f st

  let sync man _ =
    let ask = Analyses.ask_of_man man in
    record_shared_blocks man man.local;
    let expose_if_shared v (_, exposure) st =
      if Exposure.is_private exposure && is_unique_per_instance ask v && not (Writes.is_empty (G.writes (man.global (V.shared v)))) then expose_block v st
      else st
    in
    let st = Blocks.fold expose_if_shared (blocks man.local) man.local in
    with_arrays (Arrays.map (normalize_array_bounds ask) (arrays st)) st

  let body man f =
    if List.exists (fun v -> contains_handles v.vtype) (f.sformals @ f.slocals) then
      record_write man (V.executed f) `NoOffset;
    man.local

  (* The callee can access the storage of its callers through pointers. The
     state is about the variables of all frames, so it can just be passed on
     and the effects of the callee are considered when analyzing it. *)
  let enter man lval fexp f args =
    let ask = Analyses.ask_of_man man in
    let matched = GobList.combine_short f.sformals args in
    let additional = BatList.drop (List.length f.sformals) args in
    let is_passed_handle (formal, arg) = ValueDomain.Compound.is_thread_type formal.vtype && Option.is_some (storage_of_exp ask man.local arg) in
    let handles, others = List.partition is_passed_handle matched in
    let st = invalidate_all_arguments ask additional man.local in
    let st = List.fold_left (fun st (formal, arg) -> st |> poison_exp_owners arg |> expose_converted_blocks ask arg |> store_addresses ask (Var formal, NoOffset) arg) st others in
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
          if is_reachable v || not (is_private ask st v) then
            List.fold_left (fun a variable -> PoolArray.move_if_affected vdask a variable (fun _ -> None)) a (PoolArray.get_vars_in_e a)
          else a
        in
        with_arrays (Arrays.mapi forget (arrays st)) st
    in
    let passed_lengths v =
      List.filter_map (fun (formal, arg) ->
          if Cil.isIntegralType formal.vtype && same_type formal.vtype (Cilfacade.typeOf arg) && is_length man st v arg then
            Some (Lval (Var formal, NoOffset))
          else None
        ) others
    in
    let passed = Lengths.mapi (fun v _ -> LengthExps.of_list (passed_lengths v)) (lengths st) in
    let st = forget_lengths (is_local_of f) (forget_frame ask f st) in
    let st = with_lengths (Lengths.mapi (fun v exps -> LengthExps.meet exps (Lengths.find v passed)) (lengths st)) st in
    let st = List.fold_left (fun st (formal, arg) ->
        match storage_of_exp ask st arg with
        | Some source -> transfer_copy man (Scalar (formal, `NoOffset)) source st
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
    let matched = GobList.combine_short f.sformals args in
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
      | Lval (Var v, _) when is_local_of f v -> None
      | Lval (Var v, _) -> Some exp
      | CastE (k, typ, e) -> Option.map (fun e -> CastE (k, typ, e)) (substitute e)
      | BinOp (op, e1, e2, typ) ->
        begin match substitute e1, substitute e2 with
          | Some e1, Some e2 -> Some (BinOp (op, e1, e2, typ))
          | _, _ -> None
        end
      | _ -> None
    in
    let st = map_lengths (fun exps -> LengthExps.of_list (List.filter_map substitute (LengthExps.elements exps))) au in
    (* Blocks from [alloca] in the callee are gone. In case of recursion, the same abstract block may also stand for one of the caller. *)
    Blocks.fold (fun v _ st ->
        let is_dead = not (Blocks.mem v (blocks man.local)) && f_ask.Queries.f (Queries.IsAllocVar v) && not (f_ask.Queries.f (Queries.IsHeapVar v)) in
        if is_dead then
          let st = forget_written_lengths f_ask v `NoOffset (poison_var v st) in
          with_blocks (Blocks.remove v (blocks st)) st
        else st
      ) (blocks st) st

  let asm man =
    record_unknown_write man;
    poison_all man.local

  let combine_assign man lval fexp f args fc au f_ask =
    match lval with
    | Some lval ->
      let ask = Analyses.ask_of_man man in
      let st = store_addresses f_ask lval (Lval (ReturnUtil.return_lval ())) man.local in
      let st =
        if Blocks.is_empty (blocks st) || is_private_lval ask st lval then st
        else share_reachable_blocks man f_ask (Lval (ReturnUtil.return_lval ())) st
      in
      invalidate_lval ask lval (leak_to_unknown_target ask lval ~exp_ask:f_ask (Lval (ReturnUtil.return_lval ())) st)
    | None -> man.local

  (** Whether an access through [pointer] is only considered to be at an unknown address because base has no address for offsets to a null pointer.
      Such an access is undefined behavior, so it can be ignored. *)
  let is_unknown_from_null (ask: Queries.ask) pointer =
    let rec base_pointer exp =
      match exp with
      | AddrOf (Mem pointer, _)
      | StartOf (Mem pointer, _) -> base_pointer pointer
      | CastE (_, _, e) when Cil.isPointerType (Cilfacade.typeOf e) -> base_pointer e
      | BinOp ((PlusPI | IndexPI | MinusPI), e, _, _) -> base_pointer e
      | _ -> exp
    in
    let addresses = ask.f (Queries.MayPointTo (base_pointer pointer)) in
    not (AD.is_top addresses) && AD.may_be_null addresses

  let event man event oman =
    let ask = Analyses.ask_of_man man in
    match event with
    | Events.Escape escaped when UnsafeVars.is_top escaped -> poison_all man.local
    | Events.Escape escaped ->
      let st = invalidate_partition_variables ~written:false ask escaped man.local in
      UnsafeVars.fold (share_var man) escaped st
    | Events.Longjmped _ -> poison_all man.local
    | Events.Access {ad; exp; kind = Write | Free; reach; _} ->
      (* Handles may be tracked by another thread, and integers may be used by it as lengths. *)
      let may_be_tracked v =
        not (is_private ask man.local v)
        && match Cil.unrollType v.vtype with
        | TComp _ | TInt _ | TEnum _ -> true
        | _ -> contains_handles v.vtype || man.ask (Queries.IsAllocVar v) (* not the unrolled type, as [pthread_t] is recognized by its name and may be a pointer *)
      in
      AD.iter (function
          | Addr (v, offset) when may_be_tracked v -> record_write man (V.written v) (written_offset ask v offset)
          | UnknownPtr when not reach && is_unknown_from_null (Analyses.ask_of_man oman) exp -> ()
          | UnknownPtr -> record_write man V.written_unknown `NoOffset
          | Addr _
          | NullPtr
          | StrPtr _ -> ()
        ) ad;
      man.local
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
  MCP.register_analysis ~dep:["base"; "threadid"; "threadreturn"; "escape"; "access"] (module Spec : MCPSpec)
