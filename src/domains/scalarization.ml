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
    - structs with more than [ana.relation.struct-members-limit] members, because the cost of relational domains grows quickly with the number of variables. *)

open GoblintCil

module M = Messages
module VH = Hashtbl.Make (CilType.Varinfo)

(** Mapping from member variables to the struct variable and offset they represent. *)
let origins: (varinfo * offset) VH.t = VH.create 113

let origin v = VH.find_opt origins v

(** The variable declared in the program, which [v] is (a member of). *)
let owner v =
  match origin v with
  | Some (s, _) -> s
  | None -> v

let is_member v = VH.mem origins v

(** Register the member variable for a struct member.
    @return [false] if its [vid] is already used by a different member due to a hash collision.
    Then the member must not be tracked, because it couldn't be distinguished from the other one.
    This is consistent throughout the analysis because entries are never removed. *)
let register member (s, off) =
  match origin member with
  | Some (s', off') when not (CilType.Varinfo.equal s s' && String.equal (CilType.Offset.show off) (CilType.Offset.show off')) ->
    if M.tracing then M.trace "relation" "scalarization vid collision: %s.%a and %s.%a" s.vname CilType.Offset.pretty off s'.vname CilType.Offset.pretty off';
    false
  | _ ->
    VH.replace origins member (s, off);
    true

(** Like {!Cilfacade.create_var}, but
    - depends on the [vid] of the struct, because structs with the same name may exist in different functions,
    - uses a disjoint range, so it cannot collide with variables from there. *)
let member_vid s path =
  - (1 lsl 30) - Hashtbl.hash (string_of_int s.vid ^ "." ^ path) (* Hashtbl.hash returns less than 2^30 *)

let unscalarize_visitor = object
  inherit nopCilVisitor

  method! vlval = function
    | (Var v, off) ->
      begin match origin v with
        | Some (s, member_off) -> ChangeDoChildrenPost ((Var s, addOffset off member_off), Fun.id)
        | None -> DoChildren
      end
    | _ -> DoChildren
end

(** Replace member variables with the struct members they represent. *)
let unscalarize_exp e =
  if VH.length origins = 0 then
    e
  else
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

let is_same_struct t1 t2 =
  match unrollType t1, unrollType t2 with
  | TComp (c1, _), TComp (c2, _) -> CilType.Compinfo.equal c1 c2
  | _, _ -> false

module type S =
sig
  val member_offsets: typ -> offset list
  (** Offsets of all scalarizable members of a struct type. Empty for other types. *)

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

module Make (Tracked: RelationCil.Tracked): S =
struct
  let is_enabled () = GobConfig.get_bool "ana.relation.struct-members"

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
    if is_enabled () then (
      let offs = struct_offsets typ in
      let limit = GobConfig.get_int "ana.relation.struct-members-limit" in
      if limit > 0 && List.compare_length_with offs limit > 0 then
        [] (* all or nothing, so that all users agree on which members are tracked *)
      else
        offs
    )
    else
      []

  let is_scalarizable v =
    not v.vglob && not v.vaddrof && member_offsets v.vtype <> []

  (** Fields along the offset, if it is a scalarizable member of the type. *)
  let rec member_fields typ off =
    match unrollType typ, off with
    | TComp (c, _), Field (f, off') when c.cstruct && CilType.Compinfo.equal c f.fcomp && Option.is_none f.fbitfield ->
      begin match off' with
        | NoOffset when Tracked.type_tracked f.ftype -> Some [f]
        | _ -> Option.map (List.cons f) (member_fields f.ftype off')
      end
    | _, _ -> None

  let member_var v off =
    if is_scalarizable v then (
      match member_fields v.vtype off with
      | Some fields ->
        let path = String.concat "." (List.map (fun f -> f.fname) fields) in
        let f = List.hd (List.rev fields) in
        let member = {v with
                      vname = v.vname ^ "." ^ path;
                      vtype = f.ftype;
                      vattr = List.concat_map (fun f -> f.fattr) fields @ v.vattr; (* preserve goblint_relation_track attribute, which may be on struct or field *)
                      vid = member_vid v path;
                     }
        in
        if Tracked.varinfo_tracked member && register member (v, off) then
          Some member
        else
          None
      | None -> None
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
    if is_enabled () then
      visitCilExpr scalarize_visitor e
    else
      e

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
      let same_type e_lval =
        try is_same_struct (Cilfacade.typeOfLval lval) (Cilfacade.typeOfLval e_lval)
        with Cilfacade.TypeOfError _ -> false
      in
      let member_exp off =
        match e with
        | Lval e_lval when same_type e_lval -> Some (Lval (addOffsetLval off e_lval))
        | _ -> None
      in
      List.map (fun off -> (addOffsetLval off lval, member_exp off)) offs
end
