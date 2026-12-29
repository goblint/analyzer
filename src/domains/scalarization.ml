(** Scalarization of struct variables for (relational) analyses that only track scalar variables.

    A {e member} is a non-struct member (possibly in nested structs) of a local struct variable whose address is never taken.
    Such a member cannot be aliased, so it behaves exactly like a separate local variable.
    Hence, an analysis can track it, identified by the variable and offset, just like any other local variable.
    This module decides which members are tracked and splits up struct assignments accordingly.

    The following are not scalarized:
    - globals (including static locals), because other analyses (e.g. for protecting mutexes) would have to know about their members,
    - bit-fields, because assigning to them truncates to a width which is not reflected by their type,
    - (members of) unions, because they overlap,
    - array elements,
    - structs with more than {!Params.max_members} members, because the cost of relational domains grows quickly with the number of variables. *)

open GoblintCil

(** Whether assigning between the types is possible without reinterpreting structs. *)
let compatible_types t1 t2 =
  match unrollType t1, unrollType t2 with
  | TComp (c1, _), TComp (c2, _) -> CilType.Compinfo.equal c1 c2
  | TComp _, _
  | _, TComp _ -> false
  | _, _ -> true

(** Expression for the part of the value at the offset, if possible. *)
let exp_at_offset e off =
  match off, e with
  | NoOffset, _ -> Some e
  | _, Lval lval -> Some (Lval (addOffsetLval off lval))
  | _, _ -> None

module type S =
sig
  val value_offsets: typ -> offset list
  (** Offsets of all scalars which a value of the type consists of:
      just {!GoblintCil.NoOffset} for tracked types and offsets of all scalarizable members for struct types. *)

  val is_tracked: varinfo * offset -> bool
  (** Whether it is a tracked variable or a tracked member of a scalarizable struct. *)

  val scalars: varinfo list -> (varinfo * offset) list
  (** Everything tracked for declared variables:
      tracked variables are kept, scalarizable structs are replaced with their tracked members and all others are removed. *)

  val scalars_of_exp: exp -> (varinfo * offset) list
  (** Tracked variables and members which are read by the expression, without duplicates. *)

  val split_lval: lval -> lval list
  (** Split lvalue of struct type into its members, if it is scalarizable. *)

  val split_assign: lval -> exp -> (lval * exp option) list
  (** Split assignment (or argument passing) of struct type into assignments of its members, if it is scalarizable.
      The right-hand side is [None] if the member is assigned an unknown value. *)

  val members_of_exps: ('a * exp option) list -> ('a * (varinfo * offset)) list option
  (** Tracked members which right-hand sides from {!split_assign} consist of, if all of them are just a member.
      Then the entire assignment just copies members, which can be done in parallel. *)
end

module type Params =
sig
  val max_members: unit -> int
  (** Only scalarize structs with at most this many members.
      0 disables scalarization. *)
end

module Make (Tracked: RelationCil.Tracked) (Params: Params): S =
struct
  let rec struct_offsets typ =
    match unrollType typ with
    | TComp ({cstruct = true; cfields; _}, _) ->
      List.concat_map (fun f ->
          if Option.is_some f.fbitfield then
            []
          else if Tracked.type_tracked f.ftype then
            [Field (f, NoOffset)]
          else
            List.map (fun off -> Field (f, off)) (struct_offsets f.ftype)
        ) cfields
    | _ -> []

  let member_offsets typ =
    let max_members = Params.max_members () in
    if max_members > 0 then (
      let offs = struct_offsets typ in
      if List.compare_length_with offs max_members > 0 then
        [] (* all or nothing, so that all users agree on which members are tracked *)
      else
        offs
    )
    else
      []

  let value_offsets typ =
    if Tracked.type_tracked typ then
      [NoOffset]
    else
      member_offsets typ

  let is_scalarizable v =
    not v.vglob && not v.vaddrof && member_offsets v.vtype <> []

  (** Whether offset is for a (nested) scalarizable member and has suitable attributes.
      @param attrs Attributes of the variable and surrounding fields. *)
  let rec is_member_offset attrs typ off =
    match unrollType typ, off with
    | TComp (c, _), Field (f, off') when c.cstruct && CilType.Compinfo.equal c f.fcomp && Option.is_none f.fbitfield ->
      let attrs = f.fattr @ attrs in (* goblint_relation_track attribute may be on struct or field *)
      begin match off' with
        | NoOffset -> Tracked.type_tracked f.ftype && Tracked.attributes_tracked attrs
        | _ -> is_member_offset attrs f.ftype off'
      end
    | _, _ -> false

  let is_tracked_member (v, off) =
    is_scalarizable v && is_member_offset v.vattr v.vtype off

  let is_tracked (v, off) =
    match off with
    | NoOffset -> Tracked.varinfo_tracked v
    | _ -> is_tracked_member (v, off)

  let scalars vs =
    List.concat_map (fun v ->
        List.map (fun off -> (v, off)) (value_offsets v.vtype)
        |> List.filter is_tracked
      ) vs

  let scalars_of_exp e =
    let acc = ref [] in
    let visitor = object
      inherit nopCilVisitor

      method! vlval = function
        | (Var v, off) when is_tracked (v, off) ->
          acc := (v, off) :: !acc;
          SkipChildren
        | _ -> DoChildren
    end
    in
    ignore (visitCilExpr visitor e);
    BatList.unique ~eq:(fun (v1, off1) (v2, off2) -> CilType.Varinfo.equal v1 v2 && CilType.Offset.equal off1 off2) !acc

  let members_of_exps l =
    let member_of_exp = function
      | (x, Some (Lval (Var v, off))) when is_tracked_member (v, off) -> Some (x, (v, off))
      | _ -> None
    in
    let members = List.filter_map member_of_exp l in
    if List.compare_lengths members l = 0 then
      Some members
    else
      None

  let split_offsets = function
    | (Var v, off) when is_scalarizable v ->
      begin match Cilfacade.typeOffset v.vtype off with
        | typ -> member_offsets typ
        | exception Cilfacade.TypeOfError _ -> []
      end
    | _ -> []

  let split_lval lval =
    match split_offsets lval with
    | [] -> [lval]
    | offs -> List.map (fun off -> addOffsetLval off lval) offs

  let split_assign lval e =
    match split_offsets lval with
    | [] -> [(lval, Some e)]
    | offs ->
      let is_compatible =
        try compatible_types (Cilfacade.typeOfLval lval) (Cilfacade.typeOf e)
        with Cilfacade.TypeOfError _ -> false
      in
      let member_exp off = if is_compatible then exp_at_offset e off else None in
      List.map (fun off -> (addOffsetLval off lval, member_exp off)) offs
end
