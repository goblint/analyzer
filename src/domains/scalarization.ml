(** Scalarization of struct variables for (relational) analyses that only track scalar variables.

    A {e member} is a non-struct member (possibly in nested structs) of a local struct variable whose address is never taken.
    Such a member cannot be aliased, so it behaves exactly like a separate local variable.
    Hence, each member is represented by its own {!GoblintCil.varinfo}, which an analysis can handle like any other local variable.
    The analysis only has to
    + replace lvalues and expressions from the program using {!S.scalarize_lval} and {!S.scalarize_exp},
    + replace declared variables using {!S.scalar_vars},
    + split up struct assignments using {!S.split_lval} and {!S.split_assign}, and
    + translate back using {!unscalarize_exp}, {!unscalarize_ask} and {!owner} when communicating with the outside.

    The following are not scalarized:
    - globals (including static locals), because other analyses (e.g. for protecting mutexes) would have to know about their members,
    - bit-fields, because assigning to them truncates to a width which is not reflected by their type,
    - (members of) unions, because they overlap,
    - array elements,
    - structs with more than {!Params.max_members} members, because the cost of relational domains grows quickly with the number of variables. *)

open GoblintCil

module Member =
struct
  type t = {
    struct_var: CilType.Varinfo.t;
    offset: CilType.Offset.t; (** Only contains fields. *)
  } [@@deriving eq, ord, hash]

  let rec fields = function
    | Field (f, off) -> f :: fields off
    | NoOffset
    | Index _ -> []

  let name_varinfo {struct_var; offset} =
    struct_var.vname ^ CilType.Offset.show offset

  let typ {struct_var; offset} =
    match List.rev (fields offset) with
    | f :: _ -> f.ftype
    | [] -> struct_var.vtype

  let describe_varinfo _ {struct_var; _} =
    "member of " ^ struct_var.vname

  (** Similar to {!Cilfacade.create_var}, but
      - depends on the [vid] of the struct, because structs with the same name may exist in different functions,
      - uses a disjoint range, so it cannot collide with variables from there. *)
  let create_vid {struct_var; offset} =
    - (1 lsl 30) - Hashtbl.hash (string_of_int struct_var.vid ^ CilType.Offset.show offset) (* Hashtbl.hash returns less than 2^30 *)

  let create_varinfo ({struct_var; offset} as x) =
    {struct_var with
     vname = name_varinfo x;
     vtype = typ x;
     vattr = List.concat_map (fun f -> f.fattr) (fields offset) @ struct_var.vattr; (* preserve goblint_relation_track attribute, which may be on struct or field *)
     vid = create_vid x;
    }
end

(** Mapping between struct members and variables representing them. *)
module MemberMap = RichVarinfo.BiVarinfoMap.MakeCustom (Member)

(** Must be called before analyzing (another version of) a program, because its variables may have changed. *)
let reset = MemberMap.reset

let is_member = MemberMap.mem_varinfo

(** The variable declared in the program, which [v] is (a member of). *)
let owner v =
  match MemberMap.from_varinfo v with
  | Some {struct_var; _} -> struct_var
  | None -> v

let unscalarize_visitor = object
  inherit nopCilVisitor

  method! vlval = function
    | (Var v, off) ->
      begin match MemberMap.from_varinfo v with
        | Some {struct_var; offset} -> ChangeDoChildrenPost ((Var struct_var, addOffset off offset), Fun.id)
        | None -> DoChildren
      end
    | _ -> DoChildren
end

(** Replace member variables with the struct members they represent. *)
let unscalarize_exp e =
  visitCilExpr unscalarize_visitor e

(** Allow querying other analyses, which do not know about member variables, using scalarized expressions. *)
let unscalarize_ask (ask: Queries.ask): Queries.ask =
  let f (type a) (q: a Queries.t): a =
    match q with
    | EvalInt e -> ask.f (EvalInt (unscalarize_exp e))
    | MaySignedOverflow e -> ask.f (MaySignedOverflow (unscalarize_exp e))
    | IsMultiple v -> ask.f (IsMultiple (owner v))
    | q -> ask.f q
  in
  {f}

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
  val member_offsets: typ -> offset list
  (** Offsets of all scalarizable members of a struct type. Empty for other types. *)

  val value_offsets: typ -> offset list
  (** Offsets of all scalars which a value of the type consists of:
      just {!GoblintCil.NoOffset} for tracked types and {!member_offsets} for others. *)

  val scalar_vars: varinfo list -> varinfo list
  (** Tracked variables corresponding to declared variables:
      tracked variables are kept, scalarizable structs are replaced with their tracked members and all others are removed. *)

  val scalarize_lval: lval -> lval
  (** Replace struct member with corresponding member variable, if possible. *)

  val scalarize_exp: exp -> exp
  (** Replace all struct members in the expression with corresponding member variables, if possible. *)

  val split_lval: lval -> lval list
  (** Split lvalue of struct type into its members, if it is scalarizable. *)

  val split_assign: lval -> exp -> (lval * exp option) list
  (** Split assignment (or argument passing) of struct type into assignments of its members, if it is scalarizable.
      The right-hand side is [None] if the member is assigned an unknown value. *)

  val member_of_lval: lval -> varinfo option
  (** Member variable corresponding to the lvalue, if there is one. *)

  val members_of_exps: ('a * exp option) list -> ('a * varinfo) list option
  (** Member variables corresponding to right-hand sides from {!split_assign}, if all of them have one.
      Then the entire assignment just copies variables, which can be done in parallel. *)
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

  let rec is_member_offset typ off =
    match unrollType typ, off with
    | TComp (c, _), Field (f, off') when c.cstruct && CilType.Compinfo.equal c f.fcomp && Option.is_none f.fbitfield ->
      off' = NoOffset && Tracked.type_tracked f.ftype || is_member_offset f.ftype off'
    | _, _ -> false

  let member_var v off =
    if is_scalarizable v && is_member_offset v.vtype off then (
      let member = MemberMap.to_varinfo {struct_var = v; offset = off} in
      if Tracked.varinfo_tracked member then
        Some member
      else
        None
    )
    else
      None

  let scalar_vars vs =
    List.concat_map (fun v ->
        if Tracked.varinfo_tracked v then
          [v]
        else if is_scalarizable v then
          List.filter_map (member_var v) (member_offsets v.vtype)
        else
          []
      ) vs

  let member_of_lval = function
    | (Var v, (Field _ as off)) -> member_var v off
    | _ -> None

  let scalarize_lval lval =
    match member_of_lval lval with
    | Some member -> Cil.var member
    | None -> lval

  let members_of_exps l =
    let member_of_exp = function
      | (x, Some (Lval lval)) -> Option.map (fun member -> (x, member)) (member_of_lval lval)
      | _ -> None
    in
    let members = List.filter_map member_of_exp l in
    if List.compare_lengths members l = 0 then
      Some members
    else
      None

  let scalarize_visitor = object
    inherit nopCilVisitor

    method! vlval lval =
      let lval' = scalarize_lval lval in
      if lval' == lval then
        DoChildren
      else
        ChangeTo lval'
  end

  let scalarize_exp e =
    visitCilExpr scalarize_visitor e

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
