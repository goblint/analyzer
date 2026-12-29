open Goblint_lib
open OUnit2
open GoblintCil

module MakeScalarize (Params: Scalarization.Params) = Scalarization.Make (RelationCil.AutotuneTracked) (Params)

module Scalarize = MakeScalarize (struct let enabled () = true let max_members () = 16 end)
module Unlimited = MakeScalarize (struct let enabled () = true let max_members () = 0 end)
module Disabled = MakeScalarize (struct let enabled () = false let max_members () = 0 end)

let make_struct name fields =
  let comp = mkCompInfo true name (fun _ -> List.map (fun f -> (f, intType, None, [], locUnknown)) fields) [] in
  let v = {(makeVarinfo false "s" (TComp (comp, []))) with vid = 320} in
  let offset f = Field (getCompField comp f, NoOffset) in
  (v, offset)

let test_scalars _ =
  let (v, offset) = make_struct "scalars" ["x"; "y"] in
  let i = makeVarinfo false "i" intType in
  let offsets v = List.map snd (Scalarize.scalars [v]) in
  let assert_offsets msg expected actual =
    assert_bool msg (List.equal CilType.Offset.equal expected actual)
  in
  assert_offsets "struct" [offset "x"; offset "y"] (offsets v);
  assert_offsets "scalar" [NoOffset] (offsets i);
  assert_offsets "address taken" [] (offsets {v with vaddrof = true});
  assert_offsets "global" [] (offsets {v with vglob = true});
  assert_bool "entire struct" (not (Scalarize.is_tracked (v, NoOffset)))

let test_scalars_of_exp _ =
  let (v, offset) = make_struct "scalars_of_exp" ["x"; "y"] in
  let x = Lval (Var v, offset "x") in
  match Scalarize.scalars_of_exp (BinOp (PlusA, x, x, intType)) with
  | [(v', off)] ->
    assert_bool "variable" (CilType.Varinfo.equal v v');
    assert_bool "offset" (CilType.Offset.equal (offset "x") off)
  | _ -> assert_failure "expected exactly one member"

let test_limit _ =
  let fields n = List.init n (fun i -> "m" ^ string_of_int i) in
  let (at, at_offset) = make_struct "at_limit" (fields 16) in
  let (above, above_offset) = make_struct "above_limit" (fields 17) in
  assert_bool "at limit" (Scalarize.is_tracked (at, at_offset "m0"));
  assert_bool "above limit" (not (Scalarize.is_tracked (above, above_offset "m0")));
  assert_bool "no limit" (Unlimited.is_tracked (above, above_offset "m0"));
  assert_bool "disabled" (not (Disabled.is_tracked (at, at_offset "m0")))

let tests =
  "scalarizationTest" >::: [
    "scalars" >:: test_scalars;
    "scalars_of_exp" >:: test_scalars_of_exp;
    "limit" >:: test_limit;
  ]
