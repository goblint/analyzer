(** CIL utilities for relational analyses. *)

open GoblintCil

module type Tracked =
sig
  val type_tracked: typ -> bool
  val attributes_tracked: attributes -> bool
  (** Whether variables (or struct members) with the attributes should be tracked, assuming that their type is. *)

  val varinfo_tracked: varinfo -> bool
end

module TypeTracked =
struct
  let is_pthread_int_type = function
    | TNamed ({tname = ("pthread_t" | "pthread_key_t" | "pthread_once_t" | "pthread_spinlock_t"); _}, _) -> true (* on Linux these pthread types are integral *)
    | _ -> false

  let type_tracked typ =
    isIntegralType typ && not (is_pthread_int_type typ)
end

(** To be used in relational analyses. *)
module Tracked: Tracked =
struct
  include TypeTracked

  let attributes_tracked attrs =
    let hasTrackAttribute = List.exists (fun (Attr(s,_)) -> s = "goblint_relation_track") in
    not (GobConfig.get_bool "annotation.goblint_relation_track") || hasTrackAttribute attrs

  let varinfo_tracked vi =
    (* no vglob check here, because globals are allowed in relation, but just have to be handled separately *)
    type_tracked vi.vtype && attributes_tracked vi.vattr
end

(** To be used in autotuner. *)
module AutotuneTracked: Tracked =
struct
  include TypeTracked

  let isGoblintStub = List.exists (fun (Attr(s,_)) -> s = "goblint_stub")

  let attributes_tracked attrs = not (isGoblintStub attrs)

  let varinfo_tracked vi = type_tracked vi.vtype && attributes_tracked vi.vattr (* must not check for goblint_relation_track because the autotuner wants to add them based on this *)
end

module type RV =
sig
  type t
  val pretty: unit -> t -> Pretty.doc
  val to_cil_lval: t -> lval option
end

(** Render a linear constraint in signed long long arithmetic, moving negative
    terms to the right when their negation is representable. *)
let exp_of_constraint (type var) (module RV: RV with type t = var) (linear_constraint: var LinearConstraint.t) =
  let exception Unrepresentable in
  let longlong = TInt(ILongLong,[]) in

  (* Returned boolean indicates whether returned expression should be negated. *)
  let cil_exp_of_int i =
    let _, truncation = truncateCilint ILongLong i in
    if truncation = NoTruncation then
      if Z.compare i Z.zero >= 0 then
        false, Const (CInt(i,ILongLong,None))
      else
        (* attempt to negate if that does not cause an overflow *)
        let cneg, truncation = truncateCilint ILongLong (Z.neg i) in
        if truncation = NoTruncation then
          true, Const (CInt(cneg,ILongLong,None))
        else
          false, Const (CInt(i,ILongLong,None))
    else
      raise Unrepresentable
  in

  (* Returned boolean indicates whether returned expression should be negated. *)
  let cil_exp_of_linexpr_term i v =
    match RV.to_cil_lval v with
    | Some lval when IntDomain.Size.is_cast_injective ~from_type:(Cilfacade.typeOfLval lval) ~to_type:longlong ->
      let var = Cilfacade.mkCast ~kind:Explicit ~e:(Lval lval) ~newt:longlong in
      if Z.equal i Z.one then
        false, var
      else if Z.equal i Z.minus_one then
        true, var
      else (
        let flip, coeff = cil_exp_of_int i in
        let prod = BinOp(Mult, coeff, var, longlong) in
        flip, prod
      )
    | None ->
      Messages.warn ~category:Analyzer "Cannot export relational invariant: no C variable corresponds to %a" RV.pretty v;
      raise Unrepresentable
    | Some _ ->
      Messages.warn ~category:Analyzer "Cannot export relational invariant: not all values of %a fit in signed long long" RV.pretty v;
      raise Unrepresentable
  in

  (* Returned booleans indicate whether returned expressions should be negated. *)
  let cil_exp_of_linexpr (linexpr: var LinearConstraint.t) =
    let terms =
      let c = linexpr.constant in
      if Z.equal c Z.zero then
        []
      else
        [cil_exp_of_int c]
    in
    let append_summand terms (i, v) =
      cil_exp_of_linexpr_term i v :: terms
    in
    List.fold_left append_summand terms linexpr.terms
  in

  let zero = Cil.kinteger ILongLong 0 in
  try
    let terms = cil_exp_of_linexpr linear_constraint in
    let (nterms, pterms) = BatTuple.Tuple2.mapn (List.map snd) (List.partition fst terms) in (* partition terms into negative (nterms) and positive (pterms) *)
    let fold_terms terms =
      List.fold_left (fun acc term ->
          match acc with
          | None -> Some term
          | Some exp -> Some (BinOp (PlusA, exp, term, longlong))
        ) None terms
      |> BatOption.default zero
    in
    let lhs = fold_terms pterms in
    let rhs = fold_terms nterms in (* negative terms are moved from the constraint's lhs to our rhs, so they all become positive there *)
    let binop =
      match linear_constraint.comparison with
      | LinearConstraint.Eq -> Cil.Eq
      | LinearConstraint.Ge -> Cil.Ge
      | LinearConstraint.Gt -> Cil.Gt
      | LinearConstraint.Ne -> Cil.Ne
    in
    Some (BinOp(binop, lhs, rhs, intType))
  with
    Unrepresentable -> None

let invariant_exps rv invariant_constraints state =
  let include_one_var = GobConfig.get_bool "ana.relation.invariant.one-var" in
  let include_equalities = GobConfig.get_bool "witness.invariant.exact" in
  invariant_constraints ~include_one_var ~include_equalities state
  |> Seq.filter_map (exp_of_constraint rv)
