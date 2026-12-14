open OUnit2
open Goblint_lib.SparseOctagonDomain
open Oct

let assume_int o k c = assume o k (Z.of_int c)
let point o v n =
  let o = assume_int o (Unary (pos v)) n in
  assume_int o (Unary (neg (pos v))) (-n)

(* A concrete oracle independent of both DBMs and the sparse algorithms.
   The initial cube bounds every variable, so enumerating it gives exact
   maxima, not just witnesses of unsoundness. *)
let states =
  let values = [-2;-1;0;1;2] in
  List.concat_map (fun x -> List.concat_map (fun y ->
      List.map (fun z -> [|x;y;z|]) values) values) values
let templates =
  List.concat_map (fun x -> Unary x :: List.filter_map (fun y ->
      if var x < var y then Some (Binary (x,y)) else None) (List.init 6 Fun.id))
    (List.init 6 Fun.id)
let eval s =
  let lit x = if x land 1 = 0 then s.(var x) else -s.(var x) in
  function Unary x -> lit x | Binary (x,y) -> lit x + lit y
let check o ss = match o,ss with
  | None,[] -> ()
  | Some o, _::_ ->
    List.iter (fun k ->
        let m = List.fold_left (fun n s -> max n (eval s k)) min_int ss in
        assert_equal ~printer:(Option.fold ~none:"∞" ~some:Z.to_string)
          (Some (Z.of_int m)) (get o k)) templates
  | _ -> assert_failure "incorrect consistency result"
let concrete _ =
  let rng = Random.State.make [|314159|] in
  let cube = List.fold_left (fun o x -> assume_int o (Unary x) 2) (empty ()) (List.init 6 Fun.id) in
  let sample () =
    let rec loop n o ss =
      check o ss;
      if n = 0 || ss = [] then o,ss else
        let k = List.nth templates (Random.State.int rng (List.length templates)) in
        let b = Random.State.int rng 7 - 3 in
        let o = try Option.map (fun o -> assume_int o k b) o with Inconsistent -> None in
        loop (n-1) o (List.filter (fun s -> eval s k <= b) ss)
    in loop 5 (Some cube) states
  in
  for _ = 1 to 500 do
    let a,sa = sample () and b,sb = sample () in
    match a,b with
    | Some a,Some b ->
      check (Some (join a b)) (sa @ sb);
      check (try Some (meet a b) with Inconsistent -> None)
        (List.filter (fun s -> List.mem s sb) sa);
      assert_equal (List.for_all (fun s -> List.mem s sb) sa) (leq a b);
      let w = widen a b in assert_bool "widen contains both operands" (leq a w && leq b w);
      Option.iter (List.iter (fun (lhs,c) ->
          assert_equal ~msg:"each retained bound equals its previous tight value"
            (Some c) (get a lhs))) w.widening_basis;
      let n = narrow w a in assert_bool "narrow stays between operands" (leq a n && leq n w);
      (* Self-negation and overwrites must use the old RHS. *)
      let dst = Random.State.int rng 3 and src = Random.State.int rng 6 in
      check (Some (assign_offset_range a dst src (Range.point Z.one))) (List.map (fun s ->
          let r = Array.copy s in r.(dst) <- eval s (Unary src) + 1; r) sa);
      (* General affine assignment is an overapproximation. Test containment,
         including when one of the RHS variables is overwritten. *)
      let rhs = Form.add (Form.scale (Z.of_int 2) (Form.variable 0)) (Form.minus (Form.variable 1)) in
      let r = Transfer.assign a ~dst (Expr.Affine rhs) in
      List.iter (fun s ->
          let next = Array.copy s in next.(dst) <- 2*s.(0) - s.(1);
          fold (fun k c () -> assert_bool "affine image" (Z.leq (Z.of_int (eval next k)) c)) r ()) sa
    | _ -> ()
  done

let sparse_join _ =
  (* Thousands of unchanged intervals contribute zero binary entries. The
     two changed point coordinates give exactly x-y <= 0 and y-x <= 0. *)
  let rec intervals n o = if n < 2 then o else intervals (n-1) (point o n n) in
  let base = intervals 2000 (empty ()) in
  let p n = point (point base 0 n) 1 n in
  let j = join (p 0) (p 1) in
  assert_equal 2 (PairMap.cardinal j.binary);
  assert_equal (Some Z.zero) (bound j (pos 0) (neg (pos 1)))

let relational_widening _ =
  let x,y,z = pos 0,pos 1,pos 2 and p,q = pos 3,pos 4 and u,v = pos 5,pos 6 in
  let t = pos 7 in
  let stable = assume_int (assume_int (empty ()) (Unary x) 7) (Unary (neg z)) 7 in
  let stable = List.fold_left (fun o lhs -> assume_int o lhs 0) stable
      [Binary (u,neg v); Binary (x,neg t)] in
  (* Closure recovers x-z <= 0 from x <= y <= z, and p <= 0 from p +/- q <= 0.
     Both recovered bounds grow from -1, but their premises are stable. *)
  let incoming = List.fold_left (fun o lhs -> assume_int o lhs 0) stable
      [Binary (x,neg y); Binary (y,neg z); Binary (p,q); Binary (p,neg q)] in
  let old = assume_int (assume_int incoming (Binary (x,neg z)) (-1)) (Unary p) (-1) in
  let old = assume_int old (Binary (x,neg u)) 0 in
  let w = widen old incoming in
  assert_bool "all the premises survive widening" (leq w incoming && leq incoming w);
  assert_equal (Some Z.zero) (bound w x (neg z));
  assert_equal (Some Z.zero) (unary w p);
  assert_bool "repeated widening is stable" (equal w (widen w incoming))

let counter_widening _ =
  let i = pos 0 and counter = pos 1 in
  let lower = assume_int (empty ()) (Unary (neg i)) (-5) in
  let stable = assume_int lower (Binary (i,counter)) 100 in
  let upper o n = assume_int o (Unary counter) n in
  let w = widen (upper stable 19) (upper stable 20) in
  assert_equal (Some (Z.of_int 95)) (unary w counter);
  assert_equal (Some [Unary (neg i), Z.of_int (-5); Binary (i,counter), Z.of_int 100]) w.widening_basis;
  assert_bool "counter := counter preserves widening history"
    (equal w (Transfer.assign w ~dst:1 (Expr.Affine (Form.variable 1))));
  (* Losing the sum must also lose the derived 95, even though the next
     input still implies 95. Re-seeding the basis from the closure fails. *)
  let next = upper lower 95 in
  let w' = widen w next in
  assert_equal None (unary w' counter);
  assert_bool "both inputs are contained" (leq w w' && leq next w');
  assert_bool "iteration stabilizes" (equal w' (widen w' next));
  (* Hashconsing must not substitute a fresh state with the same closure. *)
  assert_bool "same closed bounds" (leq w stable && leq stable w);
  assert_bool "distinct widening operands" (not (equal w stable));
  assert_equal (Some (Z.of_int 95)) (unary (widen stable next) counter)

(* Joining [0,1]^size and [1,2]^size yields |x_i - x_j| <= 1 for every pair. *)
let dense_differences size =
  let box lo =
    List.fold_left (fun o v ->
        assume_range o (Unary (pos v)) (Some (Z.of_int lo), Some (Z.of_int (lo+1))))
      (empty ()) (List.init size Fun.id)
  in
  join (box 0) (box 1)

let independent_meet _ =
  let size = 8 in
  let dense = dense_differences size in
  let x = pos size and y = pos (size + 1) and z = pos (size + 2) in
  let z_lower = assume_int (empty ()) (Unary (neg z)) (-1) in
  let disjoint = meet z_lower dense in
  assert_bool "share the dense component's maps"
    (disjoint.binary == dense.binary && disjoint.neighbours == dense.neighbours);
  assert_bool "same as adding the isolated bound" (equal disjoint (meet dense z_lower));
  (* The dense component is independent, but z >= 1 contradicts z <= 0. *)
  assert_raises Inconsistent (fun () -> meet z_lower (assume_int dense (Unary z) 0));

  (* x-y <= 2 and y+z <= 4 imply x+z <= 6. Adding z >= 1 gives x <= 5.
     In both meets the shared variable occurs with opposite signs. *)
  let xy = assume_int (empty ()) (Binary (x,neg y)) 2 in
  let yz = assume_int dense (Binary (y,z)) 4 in
  let combined = meet xy yz in
  assert_equal (Some (Z.of_int 6)) (bound combined x z);
  let refined = meet z_lower combined in
  assert_equal (Some (Z.of_int 5)) (unary refined x);
  assert_bool "same as refining the existing component" (equal refined (meet combined z_lower));
  assert_bool "reuse unrelated neighbours" (adjacent refined (pos 0) == adjacent yz (pos 0))

let independent_widening _ =
  let size = 8 in
  let i = pos size and j = pos (size + 1) in
  let dense = dense_differences size in
  let upper x n o = assume_int o (Unary x) n in
  (* Drop i's bound when selecting the initial basis, then j's when filtering it. *)
  let old = dense |> upper i 0 |> upper j 0 in
  let first = widen old (dense |> upper i 1 |> upper j 0) in
  let second = widen first (dense |> upper j 1) in
  List.iter (fun w ->
      (* Physical equality distinguishes sharing from rebuilding an equal map. *)
      assert_bool "unrelated pairs were not rebuilt" (w.binary == dense.binary);
      assert_bool "same closure as replaying all retained constraints"
        (equal w (of_widening_basis (Option.get w.widening_basis)))) [first; second];
  assert_equal None (unary first i);
  assert_equal (Some Z.zero) (unary first j);
  assert_equal None (unary second j)

let independent_narrowing _ =
  let size = 8 in
  let x = pos size and y = pos (size + 1) in
  let upper x n o = assume_int o (Unary x) n in
  (* Widening from the centre of the cube loses the entire dense component.
     Only the independent bound x <= 10 survives. *)
  let centre = List.fold_left (fun o v -> point o v 1) (empty ()) (List.init size Fun.id) in
  let incoming = upper x 10 (dense_differences size) in
  let widened = widen (upper x 10 centre) incoming in
  let restored = narrow widened incoming in
  assert_bool "restore the component and discard stale widening history" (equal restored incoming);
  assert_bool "share the restored pairs and neighbour index"
    (restored.binary == incoming.binary && restored.neighbours == incoming.neighbours);
  assert_bool "narrowing from top does not import the incoming widening basis"
    (equal (narrow (empty ()) widened) (upper x 10 (empty ())));

  (* In the overlapping component x <= 10 stays finite. Adding y <= 3
     makes x+y <= 13 implicit, but x+y was unbounded before narrowing. *)
  let mixed = assume_int (incoming |> upper x 3 |> upper y 3) (Binary (x,y)) 5 in
  let result = narrow widened mixed in
  assert_equal (Some (Z.of_int 10)) (unary result x);
  assert_equal (Some (Z.of_int 3)) (unary result y);
  assert_equal (Some (Z.of_int 5)) (bound result x y);
  assert_bool "reuse unrelated neighbours" (adjacent result (pos 0) == adjacent mixed (pos 0))

let large_bounds _ =
  (* The old machine-int addition could turn two positive bounds negative. *)
  let c = Z.shift_left Z.one 100 in
  let o = assume (empty ()) (Unary 0) c in
  let o = assume o (Binary (1,2)) c in
  assert_equal (Some (Z.add c c)) (unary o 2)

let tight_integer _ =
  (* x+y = -1 and x-y = 0 intersect over the rationals at (-1/2,-1/2)
     but have no integer solution. The intermediate upper bound is -1,
     not 0 as with division rounding towards zero. *)
  let o = assume_int (empty ()) (Binary (0,2)) (-1) in
  let o = assume_int o (Binary (1,3)) 1 in
  let o = assume_int o (Binary (0,3)) 0 in
  assert_equal (Some Z.minus_one) (unary o 0);
  assert_raises Inconsistent (fun () -> assume_int o (Binary (1,2)) 0)

let affine coefficients c =
  List.mapi (fun v k -> Form.scale (Z.of_int k) (Form.variable v)) coefficients
  |> List.fold_left Form.add (Form.const (Z.of_int c))

let self_update_relations _ =
  let x,step,counter = pos 0,pos 1,pos 2 in
  let pre = assume_int (assume_int (empty ()) (Binary (x,neg counter)) 0)
      (Binary (neg x,counter)) 0 in
  let difference post = Form.interval post (affine [1;0;-1] 0) in
  let assigns pre rhs = Transfer.assign pre ~dst:0 (Expr.Affine (affine rhs 0)) in
  (* x := 1 - x retains x + counter = 1 even when both were unbounded. *)
  let reflected = Transfer.assign pre ~dst:0 (Expr.Affine (affine [-1] 1)) in
  assert_equal (Range.point Z.one) (Form.interval reflected (affine [1;0;1] 0));
  (* x = counter; x -= step. Only the finite ends of the change interval
     transfer, and counter is not an operand of the assignment. *)
  let at_least_one = assume_int pre (Unary (neg step)) (-1) in
  let bounded = assume_int at_least_one (Unary step) 3 in
  assert_equal (Some (Z.of_int (-3)), Some Z.minus_one) (difference (assigns bounded [1;-1]));
  assert_equal (None, Some Z.minus_one) (difference (assigns at_least_one [1;-1]));
  assert_equal (None,None) (difference (assigns pre [1;-1]));
  (* A scaled update has delta (k-1)*x; a product x*step has delta
     (step-1)*x. Positive progress only needs a lower bound. *)
  let positive_x = assume_int pre (Unary (neg x)) (-2) in
  assert_equal (Some (Z.of_int 6),None) (difference (assigns positive_x [4]));
  let pre = assume_int positive_x (Unary (neg step)) (-2) in
  let product = Expr.mul (Expr.Affine (Form.variable 0)) (Expr.Affine (Form.variable 1)) in
  assert_equal (Some (Z.of_int 2),None) (difference (Transfer.assign pre ~dst:0 product))

let affine_guards _ =
  let refine o coefficients c limit = Form.assume_le o (affine coefficients c) (Z.of_int limit) in
  let expect o lhs b = assert_equal
      ~printer:(Option.fold ~none:"∞" ~some:Z.to_string) (Some (Z.of_int b)) (get o lhs) in
  (* Two unbounded operands still yield a relation if the remainder is bounded. *)
  let sum = affine [1;1;1] 0 in
  assert_bool "unbounded remainder gives no refinement" (equal (empty ()) (Form.assume_le (empty ()) sum Z.zero));
  let o = assume_int (empty ()) (Unary (neg (pos 2))) (-3) in
  let r = Form.assume_le o sum (Z.of_int 10) in
  expect r (Binary (pos 0,pos 1)) 7;
  assert_equal None (unary r (pos 0));
  let o = assume_int o (Unary (neg (pos 1))) (-2) in
  expect (Form.assume_le o sum (Z.of_int 10)) (Unary (pos 0)) 5;
  (* Negative literals and negative, nonintegral quotients must round down. *)
  let o = assume_int (empty ()) (Unary (neg (pos 2))) (-1) in
  expect (refine o [-2;2;3] 0 0) (Binary (neg (pos 0),pos 1)) (-2);
  (* Unequal coefficients leave a residual contribution from an operand. *)
  let o = assume_int (empty ()) (Unary (neg (pos 0))) (-1) in
  let o = assume_int o (Unary (neg (pos 2))) (-2) in
  expect (refine o [3;-2;1] 0 0) (Binary (pos 0,neg (pos 1))) (-2);
  expect (refine o [3;-2] 1 0) (Binary (pos 0,neg (pos 1))) (-1);
  (* A relational remainder can be bounded even without finite intervals. *)
  let o = assume_int (empty ()) (Binary (neg (pos 2),pos 3)) (-3) in
  expect (refine o [1;1;1;-1] 0 10) (Binary (pos 0,pos 1)) 7;
  let o = List.fold_left (fun o v -> assume_int o (Unary (neg (pos v))) (-1))
      (empty ()) [0;1;2] in
  assert_raises Inconsistent (fun () -> refine o [1;1;1] 0 2);
  assert_raises Inconsistent (fun () -> refine (empty ()) [] 1 0)

let affine_guard_soundness _ =
  let rng = Random.State.make [|161803|] in
  let cube = List.fold_left (fun o x -> assume_int o (Unary x) 2) (empty ()) (List.init 6 Fun.id) in
  for _ = 1 to 500 do
    (* Nonempty relational pre-states, with independently enumerated models. *)
    let constraints = List.init 4 (fun _ ->
        List.nth templates (Random.State.int rng (List.length templates)), Random.State.int rng 4) in
    let pre = List.fold_left (fun o (lhs,c) -> assume_int o lhs c) cube constraints in
    let coefficients = List.init 3 (fun _ -> Random.State.int rng 7 - 3) in
    let c = Random.State.int rng 7 - 3 and limit = Random.State.int rng 9 - 4 in
    let survivors = List.filter (fun s ->
        List.for_all (fun (lhs,c) -> eval s lhs <= c) constraints &&
        List.fold_left (+) c (List.mapi (fun v k -> k*s.(v)) coefficients) <= limit) states in
    let result = try Some (Form.assume_le pre (affine coefficients c) (Z.of_int limit))
      with Inconsistent -> None in
    match result with
    | None -> assert_equal ~msg:"only reject infeasible guards" [] survivors
    | Some r ->
      assert_bool "guard refines pre-state" (leq r pre);
      List.iter (fun s ->
          fold (fun lhs b () ->
              assert_bool "guard preserves every satisfying state" (Z.leq (Z.of_int (eval s lhs)) b)) r ()) survivors
  done

let nonlinear_equalities _ =
  let assume_eq pre e = Transfer.assume pre Goblint_lib.GobApron.Tcons1.EQ e in
  let x = Expr.Affine (Form.variable 0) and y = Expr.Affine (Form.variable 1) in
  let const k = Expr.Affine (Form.const (Z.of_int k)) in
  let square = Expr.mul y y in
  let twice_x = Expr.mul (const 2) x in
  let range_x o = Form.interval o (Form.variable 0) in
  let y_positive = assume_int (empty ()) (Unary (neg (pos 1))) (-1) in
  let pre = assume_int y_positive (Unary (pos 1)) 3 in
  (* 2x = y*y + y: this is the accumulator guard in ps2-ll. *)
  let triangular = Expr.add (Expr.add square y) (Expr.neg twice_x) in
  assert_equal (Some Z.one,Some (Z.of_int 6)) (range_x (assume_eq pre triangular));
  (* 2x = -y*y: [-9,-1]/2 rounds inwards to [-4,-1]. *)
  let negative = Expr.add twice_x square in
  assert_equal (Some (Z.of_int (-4)),Some Z.minus_one) (range_x (assume_eq pre negative));
  assert_equal (None,Some Z.minus_one) (range_x (assume_eq y_positive negative));
  assert_raises Inconsistent (fun () -> assume_eq (point (empty ()) 1 1) negative);
  (* xy = 0 admits either axis; dividing by a coefficient containing zero
     would incorrectly exclude satisfying states. *)
  let cube = List.fold_left (fun o lit -> assume_int o (Unary lit) 2) (empty ()) [0;1;2;3] in
  assert_bool "retain both axes" (equal cube (assume_eq cube (Expr.mul x y)))

let mixed_arithmetic _ =
  let open Goblint_lib.GobApron in
  let names = Array.map Var.of_string [|"x";"y";"z"|] in
  let env = Environment.make names [||] in
  let var i = Texpr1.Var names.(i) and int i = Texpr1.Cst (Coeff.s_of_int i) in
  let bin op l r = Texpr1.Binop (op,l,r,Int,Near) in
  let interval pre e = Bounds.bound_texpr {VM.env; d=Some pre} (Texpr1.of_expr env e) in
  (* The affine subtree x-y has a finite bound even with unbounded x,y. *)
  let pre = assume_int (assume_int (empty ()) (Binary (pos 0,neg (pos 1))) 2)
      (Binary (neg (pos 0),pos 1)) (-2) in
  let pre = assume_int pre (Unary (neg (pos 2))) (-1) in
  let diff = bin Sub (var 0) (var 1) in
  let product = bin Mul diff (var 2) in
  assert_equal (Some (Some (Z.of_int 2),None)) (interval pre product);
  let neg_z = bin Sub (int 0) (var 2) in
  assert_equal (Some (None,Some Z.minus_one)) (interval pre (bin Mul neg_z (var 2)));
  assert_equal (Some (Some Z.one,None)) (interval pre (bin Mul neg_z neg_z));
  assert_equal (Some (Range.point Z.zero)) (interval pre (bin Mul (int 0) product));
  assert_equal (Some (None,None)) (interval pre (bin Div product (int 2)));
  assert_equal None (Bounds.bound_texpr {VM.env; d=None} (Texpr1.of_expr env product));
  (* Enumerate all post-states, including overwrites and a variable shared
     between two factors. Both signs occur in each input interval. *)
  let cube = List.fold_left (fun o x -> assume_int o (Unary x) 2) (empty ()) (List.init 6 Fun.id) in
  let left = bin Add (bin Mul (var 0) (var 1)) (int 1) in
  let right = bin Sub (var 2) (var 0) in
  let mixed = bin Sub (bin Mul left right) (bin Mul (var 1) (var 2)) in
  let rhs = Option.get (Expr.parse env mixed) in
  for dst = 0 to 2 do
    let post = Transfer.assign cube ~dst rhs in
    List.iter (fun s ->
        let next = Array.copy s in
        let x,y,z = s.(0),s.(1),s.(2) in
        next.(dst) <- (x*y+1)*(z-x) - y*z;
        fold (fun lhs c () -> assert_bool "mixed assignment contains image"
                 (Z.leq (Z.of_int (eval next lhs)) c)) post ()) states
  done

(* Compare unbounded systems with the Apron octagon manager. Difference
   constraints have integral extrema. For signed sums use even constants:
   rational octagonal vertices are half-integral, so doubling the RHS gives
   integral extrema and exact equality is appropriate for this oracle too. *)
let differential _ =
  let open Goblint_lib.GobApron in
  let mgr = Goblint_lib.ApronDomain.OctagonManager.mgr in
  let names = Array.init 5 (fun i -> Var.of_string (string_of_int i)) in
  let env = Environment.make names [||] in
  let array cs =
    let a = Lincons1.array_make env (List.length cs) in
    List.iteri (Lincons1.array_set a) cs; a
  in
  let reference cs = Abstract1.of_lincons_array mgr env (array cs) in
  let from_sparse = function
    | None -> Abstract1.bottom mgr env
    | Some o -> reference (D.invariant {VM.d=Some o; env})
  in
  let rng = Random.State.make [|271828|] in
  let sample signed =
    let rec loop n o cs =
      if n = 0 then o, reference cs else
        let x = Random.State.int rng 5 and delta = 1 + Random.State.int rng 4 in
        let y = (x + delta) mod 5 and raw = Random.State.int rng 15 - 5 in
        let sign () = if Random.State.bool rng then 1 else -1 in
        let sx,sy,b = if signed then sign (),sign (),2*raw else 1,-1,raw in
        let cons = Lincons1.make (Linexpr1.make env) Lincons1.SUPEQ in
        Lincons1.set_list cons [Coeff.s_of_int (-sx), names.(x); Coeff.s_of_int (-sy), names.(y)]
          (Some (Coeff.s_of_int b));
        let literal s v = if s > 0 then pos v else neg (pos v) in
        let o = try Option.map (fun o -> assume_int o (Binary (literal sx x,literal sy y)) b) o
          with Inconsistent -> None in
        loop (n-1) o (cons::cs)
    in loop 8 (Some (empty ())) []
  in
  for i = 1 to 400 do
    let signed = i mod 2 = 0 in
    let a,ra = sample signed and b,rb = sample signed in
    let same label o r = assert_bool label (Abstract1.is_eq mgr (from_sparse o) r) in
    same "constraint import" a ra;
    let rel d = {VM.env; d} in
    same "join" (D.join (rel a) (rel b)).d (Abstract1.join mgr ra rb);
    let m = try Option.bind a (fun a -> Option.map (meet a) b) with Inconsistent -> None in
    same "meet" m (Abstract1.meet mgr ra rb);
    same "projection" (Option.map (fun o -> forget o 1) a)
      (Abstract1.forget_array mgr ra [|names.(1)|] false);
    assert_equal (Abstract1.is_leq mgr ra rb)
      (match a,b with None,_ -> true | _,None -> false | Some a,Some b -> leq a b)
  done

(* Apron can insert several dimensions at the same old index. The analysis
   then takes parallel snapshots on calls, sometimes with aliased sources. *)
let environments _ =
  let open Goblint_lib.GobApron in
  let x = Var.of_string "b" and y = Var.of_string "e" in
  let t = D.add_vars (D.top ()) [x;y] in
  let t = D.map t (fun o -> point (point o 0 2) 1 5) in
  let extra = List.map Var.of_string ["c";"d";"a"] in
  let extended = D.add_vars t extra in
  let swapped = D.assign_var_parallel' extended [x;y] [y;x] in
  let r = D.remove_vars swapped extra in
  let expect t x n = assert_equal (Some (Z.of_int n))
      (unary (Option.get t.VM.d) (pos (Environment.dim_of_var t.env x))) in
  expect r x 5; expect r y 2; expect extended x 2; expect t y 5;
  let z = Var.of_string "a" in
  expect (D.assign_var extended z y) z 5; (* y's dimension shifted in extended *)
  assert_bool "copy from an absent source forgets only its destination"
    (D.equal (D.assign_var t x z) (D.forget_vars t [x]));
  assert_bool "names retain dimension order after marshaling"
    (D.equal extended (D.unmarshal (Marshal.from_string (Marshal.to_string (D.marshal extended) []) 0)));
  assert_bool "forget both, not just last" (D.is_top (D.forget_vars extended [x;y]));
  assert_bool "mutable caller sees both assignments" (let t = D.copy r in
      D.assign_var_parallel_with t [x,y;y,x]; D.equal t (D.remove_vars extended extra))

let widening_environment _ =
  let open Goblint_lib.GobApron in
  let env vs = Environment.make (Array.map Var.of_string vs) [||] in
  let old_env = env [|"i"; "t"|] and new_env = env [|"a"; "i"; "t"|] in
  let lower = assume_int (empty ()) (Unary (neg (pos 0))) (-5) in
  let stable = assume_int lower (Binary (pos 0,pos 1)) 100 in
  let state n = {VM.env=old_env; d=Some (assume_int stable (Unary (pos 1)) n)} in
  let widened = D.widen (state 19) (state 20) in
  let restored = D.unmarshal (Marshal.from_string (Marshal.to_string (D.marshal widened) []) 0) in
  assert_bool "restore the basis as well as the closure" (D.equal widened restored);
  let projected = D.remove_vars restored [Var.of_string "i"] in
  let upper_t = assume_int (empty ()) (Unary (pos 0)) 95 in
  assert_bool "removing i retains the implied t <= 95 and clears widening history"
    (equal upper_t (Option.get projected.d));
  let next = assume_int (empty ()) (Unary (neg (pos 1))) (-5) in
  let next = {VM.env=new_env; d=Some (assume_int next (Unary (pos 2)) 95)} in
  let result = Option.get (D.widen restored next).d in
  assert_equal (Some (Z.of_int (-5))) (unary result (neg (pos 1)));
  assert_equal None (unary result (pos 2));
  (* Before bases were saved, the value was an option containing exactly
     these three maps. Such dumps load as ordinary closed octagons. *)
  let old_dump = [|"i"; "t"|], Some (stable.unary, stable.binary, stable.neighbours) in
  let loaded = D.unmarshal (Marshal.from_string (Marshal.to_string old_dump []) 0) in
  assert_bool "load a pre-widening-basis dump" (D.equal {VM.env=old_env; d=Some stable} loaded)

let witness_arithmetic _ =
  (* For signed long long, x-y may overflow even though comparing x and
     y directly is safe. x+y on the other hand cannot always be emitted. *)
  let open GoblintCil.Cil in
  let var name = D.V.global (makeGlobalVar name (TInt (ILongLong,[]))) in
  let x = var "sparse_test_x" and y = var "sparse_test_y" in
  let t = D.add_vars (D.top ()) [x;y] in
  let witness y_lit =
    let t = D.map t (fun o -> assume_int o (Binary (pos 0,y_lit)) 0) in
    List.filter_map D.cil_exp_of_lincons1 (D.invariant t)
  in
  assert_equal 1 (List.length (witness (neg (pos 1))));
  assert_equal [] (witness (pos 1))

let tests = "sparse octagons" >::: [
    "exact finite cube oracle" >:: concrete;
    "self-updates preserve relations with non-operands" >:: self_update_relations;
    "join creates only necessary relations" >:: sparse_join;
    "meet reuses independent components" >:: independent_meet;
    "widening retains stable relations" >:: relational_widening;
    "widening does not re-seed derived counter bounds" >:: counter_widening;
    "widening reuses independent components" >:: independent_widening;
    "narrowing reuses independent components" >:: independent_narrowing;
    "arbitrary precision closure" >:: large_bounds;
    "fractional-only intersection" >:: tight_integer;
    "affine guard projections" >:: affine_guards;
    "affine guard concrete soundness" >:: affine_guard_soundness;
    "nonlinear equality projections" >:: nonlinear_equalities;
    "mixed arithmetic bounds and assignments" >:: mixed_arithmetic;
    "Apron unbounded octagon oracle" >:: differential;
    "dimension changes and parallel swap" >:: environments;
    "widening through marshaling and dimension changes" >:: widening_environment;
    "overflow-safe witness arithmetic" >:: witness_arithmetic;
  ]
