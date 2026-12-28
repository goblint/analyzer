open Goblint_lib
open OUnit2
open GoblintCil

module Scalarize = Scalarization.Make (RelationCil.AutotuneTracked) (struct let max_members () = 16 end)

let make_struct name fields =
  let comp = mkCompInfo true name (fun _ -> List.map (fun f -> (f, intType, None, [], locUnknown)) fields) [] in
  let v = {(makeVarinfo false "s" (TComp (comp, []))) with vid = 320} in
  let lval f = (Var v, Field (getCompField comp f, NoOffset)) in
  (v, lval)

let is_member lval = Option.is_some (Scalarize.member_of_lval lval)

let test_roundtrip _ =
  let (_, lval) = make_struct "roundtrip" ["x"; "y"] in
  let e = BinOp (PlusA, Lval (lval "x"), Lval (lval "y"), intType) in
  let e' = Scalarize.scalarize_exp e in
  assert_bool "scalarized" (not (CilType.Exp.equal e e'));
  assert_bool "unscalarized" (CilType.Exp.equal e (Scalarization.unscalarize_exp e'))

(** Members with colliding hashes must not be confused. *)
let test_collision _ =
  let (a, b) = ("f3415", "f22159") in
  let (v, lval) = make_struct "collision" [a; b] in
  let vid lval = Scalarization.Member.create_vid {struct_var = v; offset = snd lval} in
  assert_equal ~msg:"hashes collide" ~printer:string_of_int (vid (lval a)) (vid (lval b));
  let var lval = Option.get (Scalarize.member_of_lval lval) in
  assert_bool "different variables" (not (CilType.Varinfo.equal (var (lval a)) (var (lval b))));
  let e = BinOp (PlusA, Lval (lval a), Lval (lval b), intType) in
  assert_bool "not confused" (CilType.Exp.equal e (Scalarization.unscalarize_exp (Scalarize.scalarize_exp e)))

let test_limit _ =
  let fields n = List.init n (fun i -> "m" ^ string_of_int i) in
  let (_, at) = make_struct "at_limit" (fields 16) in
  let (_, above) = make_struct "above_limit" (fields 17) in
  assert_bool "at limit" (is_member (at "m0"));
  assert_bool "above limit" (not (is_member (above "m0")))

let tests =
  "scalarizationTest" >::: [
    "roundtrip" >:: test_roundtrip;
    "collision" >:: test_collision;
    "limit" >:: test_limit;
  ]
