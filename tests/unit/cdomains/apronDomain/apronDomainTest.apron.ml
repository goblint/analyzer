open GoblintCil
open OUnit2

module ApronDomain = Goblint_lib.ApronDomain
module Queries = Goblint_lib.Queries
module V = Goblint_lib.RelationDomain.V
module D = ApronDomain.D (ApronDomain.PolyhedraManager)

let dummyask : Queries.ask = {Queries.f = Queries.Result.top}

let make_state make_env rhs =
  (* Construct a state satisfying b * 3 = rhs *)
  let b = makeVarinfo false "b" intType in
  let b_exp = Lval (Var b, NoOffset) in
  let relation = BinOp (Eq, BinOp (Mult, b_exp, integer 3, intType), integer rhs, intType) in
  let b_var = V.local b in
  let env = make_env b_var in
  let state_with_relation = D.assert_inv dummyask (D.top_env env) relation false (lazy true) in
  let b_texpr = Apron.Texpr1.of_expr env (Apron.Texpr1.Var b_var) in
  state_with_relation, b_exp, b_texpr

let assert_projection ~bottom ~bounds ~value (state, b_exp, b_texpr) =
  assert_equal
    ~msg:"Apron state is bottom"
    ~printer:string_of_bool bottom (D.is_bot_env state);
  assert_equal
    ~msg:"Integer bounds of b"
    bounds (D.eval_interval dummyask state b_texpr);
  assert_equal
    ~msg:"Integer value of b"
    ~cmp:Queries.ID.equal
    ~printer:(fun value -> if Queries.ID.is_bot_ikind value then "bottom" else Queries.ID.show value)
    value (D.eval_int dummyask state b_exp (lazy true))

let four = Z.of_int 4
let bounds_of_four = (Some (Some four, Some four))

let real_variable _ =
  (* Register b as a real Apron variable while keeping the C expression integer-typed, so
     b = 13/3 survives until Goblint projects the rational bounds to integers. *)
  let b_times_three_equals = make_state (fun b -> Apron.Environment.make [||] [|b|]) in
  assert_projection ~bottom:false ~bounds:bounds_of_four ~value:(Queries.ID.of_int IInt four) (b_times_three_equals 12);
  assert_projection ~bottom:false ~bounds:None ~value:(Queries.ID.bot_of IInt) (b_times_three_equals 13)

let integer_variable _ =
  let b_times_three_equals = make_state (fun b -> Apron.Environment.make [|b|] [||]) in
  assert_projection ~bottom:false ~bounds:bounds_of_four ~value:(Queries.ID.of_int IInt four) (b_times_three_equals 12);
  (* With an integer variable, 3*b = 13 already makes the Apron state bottom. *)
  assert_projection ~bottom:true ~bounds:None ~value:(Queries.ID.bot_of IInt) (b_times_three_equals 13)

let marshal_round_trip (module D: Goblint_lib.RelationDomain.RD) _ =
  let check state =
    let bytes = Marshal.to_bytes (D.marshal state) [] in
    let restored = D.unmarshal (Marshal.from_bytes bytes 0) in
    assert_equal ~cmp:D.equal ~printer:D.show state restored
  in
  check (D.top ());
  let x = makeVarinfo false "x" intType in
  let y = makeVarinfo false "y" intType in
  let read v = Lval (Var v, NoOffset) in
  let state = D.add_vars (D.top ()) [V.local y; V.local x] in
  check state;
  let rhs = BinOp (PlusA, read x, integer 1, intType) in
  let state = D.assign_exp dummyask state (V.local y) rhs (lazy true) in
  check state;
  let bottom = D.assert_inv dummyask state (BinOp (Ne, read y, rhs, intType)) false (lazy true) in
  assert_bool "contradictory guard" (D.is_bot_env bottom);
  check bottom

let test () =
  let open Goblint_lib in
  "apronDomainTest" >::: [
    "real Apron variable" >:: real_variable;
    "integer Apron variable" >:: integer_variable;
    "marshal sparse affeq" >:: marshal_round_trip (module AffineEqualityDomain.D2 (SparseVector.SparseVector) (ListMatrix.ListMatrix));
    "marshal dense affeq" >:: marshal_round_trip (module AffineEqualityDenseDomain.D2 (ArrayVector.ArrayVector) (ArrayMatrix.ArrayMatrix));
    "marshal lin2vareq" >:: marshal_round_trip (module LinearTwoVarEqualityDomain.D2);
  ]
