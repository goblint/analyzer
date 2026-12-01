open Goblint_lib
open OUnit2
open FloatOps

module FloatInterval(Float_t: CFloatType)(Domain_t: sig
    include FloatDomain.FloatDomainBase
    val inf : unit -> t
    val minus_inf : unit -> t
  end) =
struct
  module FI = Domain_t
  module IT = IntDomain.IntDomTuple

  let to_float = Float_t.to_float
  let of_float = Float_t.of_float
  let add = Float_t.add
  let sub = Float_t.sub
  let mul = Float_t.mul
  let div = Float_t.div

  let pred x = to_float (Float_t.pred (of_float Nearest x))
  let succ x = to_float (Float_t.succ (of_float Nearest x))

  let fmax = to_float Float_t.upper_bound
  let fmin = to_float Float_t.lower_bound
  let fsmall = to_float Float_t.smallest

  let fi_zero = FI.of_const 0.
  let fi_one = FI.of_const 1.
  let fi_neg_one = FI.of_const (-.1.)
  let fi_two = FI.of_const 2.
  let fi_neg_two = FI.of_const (-2.)

  (* [FI.of_const] abstracts infinite values to Top,
     and [FI.arbitrary] does not generate explicit infinities. *)
  let fi_inf = FI.inf ()
  let fi_neg_inf = FI.minus_inf ()

  let pos_interval = FI.of_interval (1., 3.)
  let neg_interval = FI.of_interval (-3., -1.)
  let mixed_interval = FI.of_interval (-1., 1.)
  let non_neg_interval = FI.of_interval (0., 2.)
  let non_pos_interval = FI.of_interval (-2., 0.)

  let assert_equal v1 v2 =
    assert_equal ~cmp:FI.equal ~printer:FI.show v1 v2

  let itb_xor v1 v2 = (**returns true, if both bool results are either unknown or different *)
    match v1, v2 with
    | None, None
    | Some true, Some false
    | Some false, Some true -> true
    | _, _ -> false

  (**interval tests *)
  let test_FI_nan _ =
    assert_equal (FI.top ()) (FI.of_const Float.nan)

  let test_FI_nan_unequal_to_itself _ =
    let nan = FI.nan () in
    OUnit2.assert_equal (Some false) (FI.eq nan nan);
    OUnit2.assert_equal (Some true) (FI.ne nan nan)

  let test_FI_add_specific _ =
    let (+) = FI.add in
    let (=) a b = assert_equal b a in
    begin
      (FI.of_const (-. 0.)) = fi_zero;
      fi_zero + fi_one = fi_one;
      fi_neg_one + fi_one = fi_zero;
      fi_one + (FI.of_const fmax) = FI.top ();
      fi_neg_one + (FI.of_const fmin) = FI.top ();
      fi_neg_one + (FI.of_const fmax) = (FI.of_interval ((pred fmax), fmax));
      fi_one + (FI.of_const fmin) = (FI.of_interval (fmin, succ fmin));
      FI.top () + FI.top () = FI.top ();
      (FI.of_const fmin) + (FI.of_const fmax) = fi_zero;
      (FI.of_const fsmall) + (FI.of_const fsmall) = FI.of_const (fsmall +. fsmall);
      let one_plus_fsmall = to_float (Float_t.add Up (Float_t.of_float Up 1.) Float_t.smallest) in
      (FI.of_const fsmall) + (FI.of_const 1.) = FI.of_interval (1., one_plus_fsmall);
      (FI.of_interval (1., 2.)) + (FI.of_interval (2., 3.)) = FI.of_interval (3., 5.);
      (FI.of_interval (-. 2., 3.)) + (FI.of_interval (-. 100., 20.)) = FI.of_interval (-. 102., 23.);
    end

  let test_FI_sub_specific _ =
    let (-) = FI.sub in
    let (=) a b = assert_equal b a in
    begin
      fi_zero - fi_one = fi_neg_one;
      fi_neg_one - fi_one = FI.of_const (-. 2.);
      fi_one - (FI.of_const fmin) = FI.top ();
      fi_neg_one - (FI.of_const fmax) = FI.top ();
      (FI.of_const fmax) - fi_one = (FI.of_interval ((pred fmax), fmax));
      (FI.of_const fmin) - fi_neg_one = (FI.of_interval (fmin, succ fmin));
      FI.top () - FI.top () = FI.top ();
      (FI.of_const fmax) - (FI.of_const fmax) = fi_zero;
      (FI.of_const fsmall) - (FI.of_const fsmall) = fi_zero;
      (FI.of_const fsmall) - (FI.of_const 1.) = FI.of_interval (-. 1., succ (-. 1.));
      (FI.of_interval (-. 2., 3.)) - (FI.of_interval (-. 100., 20.)) = FI.of_interval (-. 22., 103.);
      (FI.of_const (-. 0.)) - fi_zero = fi_zero
    end

  let test_FI_mul_specific _ =
    let ( * ) = FI.mul in
    let (=) a b = assert_equal b a in
    begin
      fi_zero * fi_one = fi_zero;
      (FI.of_const 2.) * (FI.of_const fmin) = FI.top ();
      (FI.of_const 2.) * (FI.of_const fmax) = FI.top ();
      (FI.of_const fsmall) * (FI.of_const fmax) = FI.of_const (fsmall *. fmax);
      FI.top () * FI.top () = FI.top ();
      (FI.of_const fmax) * fi_zero = fi_zero;
      (FI.of_const fsmall) * fi_zero = fi_zero;
      (FI.of_const fsmall) * fi_one = FI.of_const fsmall;
      (FI.of_const fmax) * fi_one = FI.of_const fmax;
      (FI.of_const 2.) * (FI.of_const 0.5) = fi_one;
      (FI.of_interval (-. 2., 3.)) * (FI.of_interval (-. 100., 20.)) = FI.of_interval (-. 300., 200.);

      let up = if Float_t.name <> "float" then succ 1.00000000000000222 else succ (succ 1.00000000000000111 *. succ 1.00000000000000111) in
      begin
        (FI.of_const 1.00000000000000111) * (FI.of_const 1.00000000000000111) = FI.of_interval (1.00000000000000222 , up);
        (FI.of_const (-. 1.00000000000000111)) * (FI.of_const 1.00000000000000111) = FI.of_interval (-. up, -. 1.00000000000000222)
      end
    end

  let test_FI_div_specific _ =
    let (/) = FI.div in
    let (=) a b = assert_equal b a in
    begin
      fi_zero / fi_one = fi_zero;
      (FI.of_const 2.) / fi_zero = FI.top ();
      fi_zero / fi_zero = FI.nan ();
      (FI.of_const fmax) / (FI.of_const fsmall) = FI.top ();
      (FI.of_const fmin) / (FI.of_const fsmall) = FI.top ();
      FI.top () / FI.top () = FI.top ();
      fi_zero / fi_one = fi_zero;
      (FI.of_const fsmall) / fi_one = FI.of_const fsmall;
      (FI.of_const fsmall) / (FI.of_const fsmall) = fi_one;
      (FI.of_const fmax) / (FI.of_const fmax) = fi_one;
      (FI.of_const fmax) / fi_one = FI.of_const fmax;
      (FI.of_const 2.) / (FI.of_const 0.5) = (FI.of_const 4.);
      (FI.of_const 4.) / (FI.of_const 2.) = (FI.of_const 2.);
      (FI.of_interval (-. 2., 3.)) / (FI.of_interval (-. 100., 20.)) = FI.top ();
      (FI.of_interval (6., 10.)) / (FI.of_interval (2., 3.)) = (FI.of_interval (2., 5.));

      (FI.of_const 1.) / (FI.of_const 3.) = (FI.of_interval (pred 0.333333333333333370340767487505, 0.333333333333333370340767487505));
      (FI.of_const (-. 1.)) / (FI.of_const 3.) = (FI.of_interval (-. 0.333333333333333370340767487505, succ (-. 0.333333333333333370340767487505)))
    end

  let test_FI_casti2f_specific _ =
    let cast_bool a b =
      assert_equal b (FI.of_int (IT.of_int IBool (Z.of_int a))) in
    begin
      cast_bool 0 fi_zero;
      cast_bool 1 fi_one
    end;
    let cast a b = assert_equal b (FI.of_int a) in
    begin
      GobConfig.set_bool "ana.int.interval" true;
      PrecisionUtil.reset_lazy ();
      cast (IT.top_of IInt) (FI.of_interval (-2147483648.,2147483647.));
      cast (IT.top_of IBool) (FI.of_interval (0., 1.));
      cast (IT.of_int IInt Z.zero) fi_zero;
      cast (IT.of_int IInt Z.one) fi_one;
      (* no IChar because char has unknown signedness (particularly, unsigned on arm64) *)
      cast (IT.of_interval IUChar (Z.zero, Z.of_int 128)) (FI.of_interval (0., 128.));
      cast (IT.of_interval ISChar (Z.of_int (-8), Z.of_int (-1))) (FI.of_interval (-. 8., - 1.));
      cast (IT.of_interval IUInt (Z.of_int 2, Z.of_int 100)) (FI.of_interval (2., 100.));
      cast (IT.of_interval IInt (Z.of_int (- 100), Z.of_int 100)) (FI.of_interval (-. 100., 100.));
      cast (IT.of_interval IUShort (Z.of_int 2, Z.of_int 100)) (FI.of_interval (2., 100.));
      cast (IT.of_interval IShort (Z.of_int (- 100), Z.of_int 100)) (FI.of_interval (-. 100., 100.));

      cast (IT.of_interval IULong (Z.zero, Z.of_int64 Int64.max_int)) (FI.of_interval (0., 9223372036854775807.));
      cast (IT.of_interval IULong (Z.zero, Z.of_int64 (9223372036854775806L))) (FI.of_interval (0., 9223372036854775807.));
      cast (IT.of_interval ILong (Z.of_int64 Int64.min_int, Z.zero)) (FI.of_interval (-. 9223372036854775808., 0.));
      cast (IT.of_interval ILong (Z.of_int (- 100), Z.of_int 100)) (FI.of_interval (-. 100., 100.));
      cast (IT.of_interval IULongLong (Z.zero, Z.of_int64 Int64.max_int)) (FI.of_interval (0., 9223372036854775807.));
      cast (IT.of_interval IULongLong (Z.zero, Z.of_int64 (9223372036854775806L))) (FI.of_interval (0., 9223372036854775807.));
      cast (IT.of_interval ILongLong (Z.of_int64 Int64.min_int, Z.zero)) (FI.of_interval (-. 9223372036854775808., 0.));
      cast (IT.of_interval ILongLong (Z.of_int (- 100), Z.of_int 100)) (FI.of_interval (-. 100., 100.));
      GobConfig.set_bool "ana.int.interval" false;
      PrecisionUtil.reset_lazy ();
    end

  let test_FI_castf2i_specific _ =
    let cast ikind a b =
      OUnit2.assert_equal ~cmp:IT.equal ~printer:IT.show b (FI.to_int ikind a) in
    begin
      GobConfig.set_bool "ana.int.interval" true;
      PrecisionUtil.reset_lazy ();
      cast IInt (FI.of_interval (-2147483648.,2147483647.)) (IT.top_of IInt);
      cast IInt (FI.of_interval (-9999999999.,9999999999.)) (IT.top_of IInt);
      cast IInt (FI.of_interval (-10.1,20.9)) (IT.of_interval IInt ( Z.of_int (-10),  Z.of_int 20));
      cast IBool (FI.of_interval (0.,1.)) (IT.top_of IBool);
      cast IBool (FI.of_interval (-9999999999.,9999999999.)) (IT.top_of IBool);
      cast IBool fi_one (IT.of_bool IBool true);
      cast IBool fi_zero (IT.of_bool IBool false);

      (* no IChar because char has unknown signedness (particularly, unsigned on arm64) *)
      cast IUChar (FI.of_interval (0.123, 128.999)) (IT.of_interval IUChar (Z.zero, Z.of_int 128));
      cast ISChar (FI.of_interval (-. 8.0000000, 127.)) (IT.of_interval ISChar (Z.of_int (-8), Z.of_int 127));
      cast IUInt (FI.of_interval (2., 100.)) (IT.of_interval IUInt (Z.of_int 2, Z.of_int 100));
      cast IInt (FI.of_interval (-. 100.2, 100.1)) (IT.of_interval IInt (Z.of_int (- 100), Z.of_int 100));
      cast IUShort (FI.of_interval (2., 100.)) (IT.of_interval IUShort (Z.of_int 2, Z.of_int 100));
      cast IShort (FI.of_interval (-. 100., 100.)) (IT.of_interval IShort (Z.of_int (- 100), Z.of_int 100));

      cast IULong (FI.of_interval (0., 9223372036854775808.)) (IT.of_interval IULong (Z.zero, Z.of_string "9223372036854775808"));
      cast ILong (FI.of_interval (-. 9223372036854775808., 0.)) (IT.of_interval ILong (Z.of_string "-9223372036854775808", Z.zero));
      cast ILong (FI.of_interval (-. 100.99999, 100.99999)) (IT.of_interval ILong (Z.of_int (- 100), Z.of_int 100));
      cast IULongLong (FI.of_interval (0., 9223372036854775808.)) (IT.of_interval IULongLong (Z.zero, Z.of_string "9223372036854775808"));
      cast ILongLong (FI.of_interval (-. 9223372036854775808., 0.)) (IT.of_interval ILongLong ((Z.of_string "-9223372036854775808"), Z.zero));
      cast ILongLong  (FI.of_interval (-. 100., 100.)) (IT.of_interval ILongLong (Z.of_int (- 100), Z.of_int 100));
      GobConfig.set_bool "ana.int.interval" false;
      PrecisionUtil.reset_lazy ();
    end

  let test_FI_meet_specific _ =
    let check_meet a b c =
      assert_equal c (FI.meet a b) in
    begin
      check_meet (FI.top ()) (FI.top ()) (FI.top ());
      check_meet (FI.top ()) fi_one fi_one;
      check_meet fi_zero fi_one (FI.bot ());
      check_meet (FI.of_interval (0., 10.)) (FI.of_interval (5., 20.)) (FI.of_interval (5., 10.));
    end

  let test_FI_join_specific _ =
    let check_join a b c =
      assert_equal c (FI.join a b) in
    begin
      check_join (FI.top ()) (FI.top ()) (FI.top ());
      check_join (FI.top ()) fi_one (FI.top ());
      check_join (FI.of_interval (0., 10.)) (FI.of_interval (5., 20.)) (FI.of_interval (0., 20.));
    end

  let test_FI_leq_specific _ =
    let check_leq flag a b =
      OUnit2.assert_equal flag (FI.leq a b) in
    begin
      check_leq true (FI.top ()) (FI.top ());
      check_leq true fi_one fi_one;
      check_leq false fi_one fi_zero;
      check_leq true (FI.of_interval (5., 20.)) (FI.of_interval (0., 20.));
      check_leq false (FI.of_interval (0., 20.)) (FI.of_interval (5., 20.));
      check_leq true (FI.of_interval (1., 19.)) (FI.of_interval (0., 20.));
      check_leq false (FI.of_interval (0., 20.)) (FI.of_interval (20.0001, 20.0002));
    end

  let test_FI_widen_specific _ =
    let check_widen a b c =
      assert_equal c (FI.widen a b) in
    begin
      check_widen (FI.top ()) (FI.top ()) (FI.top ());
      check_widen fi_zero (FI.top ()) (FI.top ());
      check_widen (FI.top ()) fi_one (FI.top ());
      check_widen fi_zero fi_one (FI.of_interval (0., fmax));
      check_widen fi_one fi_zero (FI.of_interval (fmin, 1.));
      check_widen fi_one (FI.of_interval (0., 2.)) (FI.of_interval (fmin, fmax));
    end

  let test_FI_narrow_specific _ =
    let check_narrow a b c =
      assert_equal c (FI.narrow a b) in
    begin
      check_narrow (FI.top ()) (FI.top ()) (FI.top ());
      check_narrow fi_zero (FI.top ()) fi_zero;
      check_narrow (FI.top ()) fi_zero fi_zero;
      check_narrow fi_zero fi_one fi_zero;
    end

  let test_FI_ArithmeticOnFloatBot _ =
    begin
      assert_raises (FloatDomain.ArithmeticOnFloatBot ("minimal "^(FI.show (FI.bot ())))) (fun() -> (FI.minimal (FI.bot ())));
      assert_raises (FloatDomain.ArithmeticOnFloatBot ("to_int "^(FI.show (FI.bot ())))) (fun() -> (FI.to_int IInt (FI.bot ())));
      assert_raises (FloatDomain.ArithmeticOnFloatBot ((FI.show (FI.bot ()))^" op "^(FI.show fi_zero))) (fun() -> (FI.add (FI.bot ()) fi_zero));
      assert_raises (FloatDomain.ArithmeticOnFloatBot ((FI.show (FI.bot ()))^" op "^(FI.show fi_zero))) (fun() -> (FI.lt (FI.bot ()) fi_zero));
      assert_raises (FloatDomain.ArithmeticOnFloatBot ("unop "^(FI.show (FI.bot ())))) (fun() -> (FI.acos (FI.bot ())));
    end

  let test_FI_infinity_add _ =
    List.iter (fun (a, b, expected) -> assert_equal expected (FI.add a b)) [
      fi_inf, fi_neg_inf, FI.nan ();
      fi_inf, fi_inf, fi_inf;
      fi_inf, fi_two, fi_inf;
      fi_two, fi_inf, fi_inf;
      fi_two, fi_neg_inf, fi_neg_inf;
      fi_neg_inf, fi_neg_inf, fi_neg_inf;
      fi_neg_inf, fi_two, fi_neg_inf;
      fi_neg_inf, fi_inf, FI.nan ();
    ]

  let test_FI_infinity_sub _ =
    List.iter (fun (a, b, expected) -> assert_equal expected (FI.sub a b)) [
      fi_inf, fi_inf, FI.nan ();
      fi_inf, fi_neg_inf, fi_inf;
      fi_neg_inf, fi_inf, fi_neg_inf;
      fi_neg_inf, fi_neg_inf, FI.nan ();
      fi_inf, fi_two, fi_inf;
      fi_neg_inf, fi_two, fi_neg_inf;
      fi_two, fi_inf, fi_neg_inf;
      fi_two, fi_neg_inf, fi_inf;
    ]

  let test_FI_infinity_mul _ =
    List.iter (fun (a, b, expected) ->
        assert_equal expected (FI.mul a b);
        assert_equal expected (FI.mul b a)
      ) [
      fi_neg_inf, fi_neg_inf, fi_inf;
      fi_neg_inf, fi_two, fi_neg_inf;
      fi_neg_inf, fi_neg_two, fi_inf;
      fi_inf, fi_inf, fi_inf;
      fi_inf, fi_neg_inf, fi_neg_inf;
      fi_inf, fi_two, fi_inf;
      fi_inf, fi_neg_two, fi_neg_inf;
    ];
    assert_equal (FI.nan ()) (FI.mul fi_inf fi_zero);
    assert_equal (FI.nan ()) (FI.mul fi_neg_inf fi_zero)
  (* assert_equal (FI.nan ()) (FI.mul fi_zero fi_inf); *)
  (* assert_equal (FI.nan ()) (FI.mul fi_zero fi_neg_inf) *)
  (* TODO: Multiplication by zero should be commutative, but this is asymmetric.
     zero as the first argument currently returns Top instead of NaN.
     Move cases to list above when resolved. *)

  let test_FI_infinity_intervals_mul _ =
    List.iter (fun (a, b, expected) ->
        assert_equal expected (FI.mul a b);
        assert_equal expected (FI.mul b a)
      ) [
      pos_interval, fi_inf, fi_inf;
      pos_interval, fi_neg_inf, fi_neg_inf;
      neg_interval, fi_inf, fi_neg_inf;
      neg_interval, fi_neg_inf, fi_inf;

      mixed_interval, fi_inf, FI.top ();
      mixed_interval, fi_neg_inf, FI.top ();

      non_neg_interval, fi_inf, FI.top ();
      non_neg_interval, fi_neg_inf, FI.top ();
      non_pos_interval, fi_inf, FI.top ();
      non_pos_interval, fi_neg_inf, FI.top ();
    ]

  let test_FI_infinity_div _ =
    List.iter (fun (a, b, expected) -> assert_equal expected (FI.div a b)) [
      fi_neg_inf, fi_two, fi_neg_inf;
      fi_neg_inf, fi_neg_two, fi_inf;
      fi_inf, fi_two, fi_inf;
      fi_inf, fi_neg_two, fi_neg_inf;
      fi_two, fi_inf, fi_zero;
      fi_two, fi_neg_inf, fi_zero;
      fi_neg_two, fi_inf, fi_zero;
      fi_neg_two, fi_neg_inf, fi_zero;
      fi_inf, fi_inf, FI.nan ();
      fi_inf, fi_neg_inf, FI.nan ();
      fi_neg_inf, fi_inf, FI.nan ();
      fi_neg_inf, fi_neg_inf, FI.nan ();
      fi_inf, fi_zero, FI.top ();
      fi_neg_inf, fi_zero, FI.top ();
      fi_zero, fi_inf, fi_zero;
      fi_zero, fi_neg_inf, fi_zero;
    ]

  let test_FI_infinity_intervals_div _ =
    List.iter (fun (x, expected_pos, expected_neg) ->
        assert_equal expected_pos (FI.div fi_inf x);
        assert_equal expected_neg (FI.div fi_neg_inf x);
        assert_equal fi_zero (FI.div x fi_inf);
        assert_equal fi_zero (FI.div x fi_neg_inf)
      ) [
      pos_interval, fi_inf, fi_neg_inf;
      neg_interval, fi_neg_inf, fi_inf;
      mixed_interval, FI.top (), FI.top ();
      non_neg_interval, FI.top (), FI.top ();
      non_pos_interval, FI.top (), FI.top ();
    ]

  let test_FI_infinity_comparisons _ =
    List.iter (fun (a, b, order) ->
        OUnit2.assert_equal (Some (order = 0)) (FI.eq a b);
        OUnit2.assert_equal (Some (order <> 0)) (FI.ne a b);
        OUnit2.assert_equal (Some (order < 0)) (FI.lt a b);
        OUnit2.assert_equal (Some (order > 0)) (FI.gt a b);
        OUnit2.assert_equal (Some (order <= 0)) (FI.le a b);
        OUnit2.assert_equal (Some (order >= 0)) (FI.ge a b)
      ) [
      fi_inf, fi_inf, 0;
      fi_neg_inf, fi_neg_inf, 0;
      fi_inf, fi_neg_inf, 1;
      fi_neg_inf, fi_inf, -1;
      fi_neg_inf, fi_two, -1;
      fi_two, fi_neg_inf, 1;
      fi_inf, fi_two, 1;
      fi_two, fi_inf, -1;
    ]

  let test_FI_infinity_minmax _ =
    List.iter (fun (a, b, expected_min, expected_max) ->
        assert_equal expected_min (FI.fmin a b);
        assert_equal expected_max (FI.fmax a b)
      ) [
      fi_inf, fi_two, fi_two, fi_inf;
      fi_two, fi_inf, fi_two, fi_inf;
      fi_neg_inf, fi_two, fi_neg_inf, fi_two;
      fi_two, fi_neg_inf, fi_neg_inf, fi_two;
      fi_inf, fi_neg_inf, fi_neg_inf, fi_inf;
      fi_neg_inf, fi_inf, fi_neg_inf, fi_inf;
      fi_inf, fi_inf, fi_inf, fi_inf;
      fi_neg_inf, fi_neg_inf, fi_neg_inf, fi_neg_inf;
    ]

  let test_FI_infinity_neg _ =
    assert_equal fi_inf (FI.neg fi_neg_inf);
    assert_equal fi_neg_inf (FI.neg fi_inf)

  let test_FI_minmax_specific _ =
    List.iter (fun (a, b, expected_min, expected_max) ->
        assert_equal expected_min (FI.fmin a b);
        assert_equal expected_min (FI.fmin b a);
        assert_equal expected_max (FI.fmax a b);
        assert_equal expected_max (FI.fmax b a)
      ) [
      (* Disjoint intervals *)
      FI.of_interval (1., 2.), FI.of_interval (3., 4.),
      FI.of_interval (1., 2.), FI.of_interval (3., 4.);

      (* Overlapping intervals *)
      FI.of_interval (-2., 3.), FI.of_interval (1., 5.),
      FI.of_interval (-2., 3.), FI.of_interval (1., 5.);

      (* Nested intervals *)
      FI.of_interval (1., 5.), FI.of_interval (2., 3.),
      FI.of_interval (1., 3.), FI.of_interval (2., 5.);

      (* Identical operands *)
      FI.of_interval (1., 3.), FI.of_interval (1., 3.),
      FI.of_interval (1., 3.), FI.of_interval (1., 3.);

      (* Special values *)
      FI.nan (), fi_one, fi_one, fi_one;
      FI.nan (), FI.nan (), FI.nan (), FI.nan ();
      FI.top (), fi_one, FI.top (), FI.top ();
      FI.top (), FI.top (), FI.top (), FI.top ();
      FI.top (), FI.nan (), FI.top (), FI.top ();
    ]

  let test_FI_classification _ =
    List.iter (fun (x, finite, infinite, nan, normal, sign) ->
        let check name expected actual =
          OUnit2.assert_equal
            ~msg:(Printf.sprintf "%s (%s)" name (FI.show x))
            expected actual
        in
        check "isfinite" finite (FI.isfinite x);
        check "isinf" infinite (FI.isinf x);
        check "isnan" nan (FI.isnan x);
        check "isnormal" normal (FI.isnormal x);
        check "signbit" sign (FI.signbit x)
      ) [
      (* Finite singletons *)
      fi_zero, Some true, Some false, Some false, Some false, None;
      fi_one, Some true, Some false, Some false, Some true, Some false;
      fi_neg_one, Some true, Some false, Some false, Some true, Some true;
      (* Special values *)
      fi_inf, Some false, Some true, Some false, Some false, Some false;
      fi_neg_inf, Some false, Some true, Some false, Some false, Some true;
      FI.nan (), Some false, Some false, Some true, Some false, None;
      FI.top (), None, None, None, None, None;
      (* Finite intervals *)
      pos_interval, Some true, Some false, Some false, Some true, Some false;
      neg_interval, Some true, Some false, Some false, Some true, Some true;
      mixed_interval, Some true, Some false, Some false, None, None;
      non_neg_interval, Some true, Some false, Some false, None, None;
      non_pos_interval, Some true, Some false, Some false, None, None;
      (* Normal/subnormal boundaries *)
      FI.of_const fsmall, Some true, Some false, Some false, Some true, Some false;
      FI.of_const (-. fsmall), Some true, Some false, Some false, Some true, Some true;
      FI.of_const (pred fsmall), Some true, Some false, Some false, Some false, Some false;
      FI.of_const (-. (pred fsmall)), Some true, Some false, Some false, Some false, Some true;
      FI.of_interval (pred fsmall, fsmall), Some true, Some false, Some false, None, Some false;
      FI.of_interval (-. fsmall, -. (pred fsmall)), Some true, Some false, Some false, None, Some true;
    ]

  let test_FI_interval_constructors _ =
    List.iter (fun x ->
        assert_equal (FI.of_interval (x, fmax)) (FI.starting x);
        assert_equal (FI.of_interval (succ x, fmax)) (FI.starting_after x);
        assert_equal (FI.of_interval (fmin, x)) (FI.ending x);
        assert_equal (FI.of_interval (fmin, pred x)) (FI.ending_before x)
      ) [-1.; 0.; 1.;];
    assert_equal (FI.of_interval (fmin, fmax)) FI.finite

  let test_FI_rounding_specific _ =
    List.iter (fun (x, expected_floor, expected_ceil) ->
        assert_equal expected_floor (FI.floor x);
        assert_equal expected_ceil (FI.ceil x)
      ) [
      fi_zero, fi_zero, fi_zero;
      fi_one, fi_one, fi_one;
      fi_neg_one, fi_neg_one, fi_neg_one;

      FI.of_interval (1.25, 3.75), FI.of_interval (1., 3.), FI.of_interval (2., 4.);
      FI.of_interval (-3.75, -1.25), FI.of_interval (-4., -2.), FI.of_interval (-3., -1.);
      FI.of_interval (-1.25, 2.75), FI.of_interval (-2., 2.), FI.of_interval (-1., 3.);
      FI.of_interval (-2., 4.), FI.of_interval (-2., 4.), FI.of_interval (-2., 4.);

      FI.of_const (-. fsmall), FI.top (), fi_zero;
      FI.of_const fsmall, fi_zero, FI.top ();
    ]

  let test_FI_rounding_special _ =
    List.iter (fun x ->
        assert_equal x (FI.floor x);
        assert_equal x (FI.ceil x)
      ) [
      fi_inf;
      fi_neg_inf;
      FI.nan ();
      FI.top ();
    ]

  let test_FI_inverse_rounding _ =
    List.iter (fun (l, h) ->
        let x = FI.of_interval (l, h) in
        assert_equal (FI.of_interval (l -. 1., h)) (FI.inv_ceil x);
        assert_equal (FI.of_interval (succ (l -. 1.), h)) (FI.inv_ceil ~asPreciseAsConcrete:true x);
        assert_equal (FI.of_interval (l, h +. 1.)) (FI.inv_floor x);
        assert_equal (FI.of_interval (l, pred (h +. 1.))) (FI.inv_floor ~asPreciseAsConcrete:true x)
      ) [2., 4.; -4., -2.; -2., 4.; 0., 0.; 1., 1.];

    (* At this magnitude, consecutive integers are no longer representable in either F32 or F64. *)
    let large = 2. ** 55. in
    let x = FI.of_const large in
    assert_equal (FI.of_interval (pred large, large)) (FI.inv_ceil x);
    assert_equal x (FI.inv_ceil ~asPreciseAsConcrete:true x);
    assert_equal (FI.of_interval (large, succ large)) (FI.inv_floor x);
    assert_equal x (FI.inv_floor ~asPreciseAsConcrete:true x)

  let test_FI_inverse_rounding_special _ =
    (* TODO: Inverse rounding currently overapproximates all non-bottom special values with Top. *)
    List.iter (fun x ->
        assert_equal (FI.top ()) (FI.inv_floor x);
        assert_equal (FI.top ()) (FI.inv_ceil x)
      ) [
      fi_inf;
      fi_neg_inf;
      FI.nan ();
      FI.top ();
    ]

  let test_FI_fabs _ =
    List.iter (fun (x, expected) ->
        assert_equal expected (FI.fabs x)
      ) [
      fi_zero, fi_zero;
      fi_one, fi_one;
      fi_neg_one, fi_one;

      pos_interval, pos_interval;
      neg_interval, FI.neg neg_interval;
      mixed_interval, FI.of_interval (0., 1.);

      FI.of_interval (-4., 2.), FI.of_interval (0., 4.);
      FI.of_interval (-2., 4.), FI.of_interval (0., 4.);
      FI.of_interval (-4., 0.), FI.of_interval (0., 4.);
      FI.of_interval (0., 4.), FI.of_interval (0., 4.);

      fi_inf, fi_inf;
      fi_neg_inf, fi_inf;
      FI.nan (), FI.nan ();
      FI.top (), FI.top ();
    ]

  let test_FI_inv_fabs _ =
    List.iter (fun (x, expected) ->
        assert_equal expected (FI.inv_fabs x)
      ) [
      fi_zero, fi_zero;
      fi_one, FI.of_interval (-1., 1.);
      fi_neg_one, FI.bot ();

      FI.of_interval (2., 4.), FI.of_interval (-4., 4.);
      FI.of_interval (-4., -2.), FI.bot ();
      FI.of_interval (-4., 2.), FI.of_interval (-2., 2.);
      FI.of_interval (-4., 0.), fi_zero;
      FI.of_interval (0., 4.), FI.of_interval (-4., 4.);

      fi_inf, FI.top ();
      fi_neg_inf, FI.bot ();
      FI.nan (), FI.nan ();
      FI.top (), FI.top ();
    ]

  (**interval tests using QCheck arbitraries *)
  let test_FI_not_bot =
    QCheck.Test.make ~name:"test_FI_not_bot" (FI.arbitrary ()) (fun arg ->
        not (FI.is_bot arg))

  let test_FI_of_const_not_bot =
    QCheck.Test.make ~name:"test_FI_of_const_not_bot" QCheck.float (fun arg ->
        not (FI.is_bot (FI.of_const arg)))

  let test_FI_div_zero_result_top =
    QCheck.Test.make ~name:"test_FI_div_zero_result_top" (FI.arbitrary ()) (fun arg ->
        let res = FI.div arg (FI.of_const 0.) in
        if FI.equal arg fi_zero
        then FI.equal res (FI.nan ())
        else FI.is_top res)

  let test_FI_accurate_neg =
    QCheck.Test.make ~name:"test_FI_accurate_neg" QCheck.float (fun arg ->
        FI.equal (FI.of_const (-.arg)) (FI.neg (FI.of_const arg)))

  let test_FI_lt_xor_ge =
    QCheck.Test.make ~name:"test_FI_lt_xor_ge" (QCheck.pair (FI.arbitrary ()) (FI.arbitrary ())) (fun (arg1, arg2) ->
        itb_xor (FI.lt arg1 arg2) (FI.ge arg1 arg2))

  let test_FI_gt_xor_le =
    QCheck.Test.make ~name:"test_FI_gt_xor_le" (QCheck.pair (FI.arbitrary ()) (FI.arbitrary ())) (fun (arg1, arg2) ->
        itb_xor (FI.gt arg1 arg2) (FI.le arg1 arg2))

  let test_FI_eq_xor_ne =
    QCheck.Test.make ~name:"test_FI_eq_xor_ne" (QCheck.pair (FI.arbitrary ()) (FI.arbitrary ())) (fun (arg1, arg2) ->
        itb_xor (FI.eq arg1 arg2) (FI.ne arg1 arg2))

  let test_FI_nan_unequal_to_all =
    QCheck.Test.make ~name:"test_FI_nan_unequal_to_all" (FI.arbitrary ()) (fun arg ->
        let nan = FI.nan () in
        FI.eq nan arg = Some false && FI.eq arg nan = Some false &&
        FI.ne nan arg = Some true && FI.ne arg nan = Some true)

  let test_FI_add =
    QCheck.Test.make ~name:"test_FI_add" (QCheck.pair QCheck.float QCheck.float) (fun (arg1, arg2) ->
        let result = FI.add (FI.of_const arg1) (FI.of_const arg2) in
        (FI.leq (FI.of_const (to_float (add Up (of_float Nearest arg1) (of_float Nearest arg2)))) result) &&
        (FI.leq (FI.of_const (to_float (add Down (of_float Nearest arg1) (of_float Nearest arg2)))) result))

  let test_FI_sub =
    QCheck.Test.make ~name:"test_FI_sub" (QCheck.pair QCheck.float QCheck.float) (fun (arg1, arg2) ->
        let result = FI.sub (FI.of_const arg1) (FI.of_const arg2) in
        (FI.leq (FI.of_const (to_float (sub Up (of_float Nearest arg1) (of_float Nearest arg2)))) result) &&
        (FI.leq (FI.of_const (to_float (sub Down (of_float Nearest arg1) (of_float Nearest arg2))))) result)

  let test_FI_mul =
    QCheck.Test.make ~name:"test_FI_mul" (QCheck.pair QCheck.float QCheck.float) (fun (arg1, arg2) ->
        let result = FI.mul (FI.of_const arg1) (FI.of_const arg2) in
        (FI.leq (FI.of_const (to_float (mul Up (of_float Nearest arg1) (of_float Nearest arg2)))) result) &&
        (FI.leq (FI.of_const (to_float (mul Down (of_float Nearest arg1) (of_float Nearest arg2)))) result))


  let test_FI_div =
    QCheck.Test.make ~name:"test_FI_div" (QCheck.pair QCheck.float QCheck.float) (fun (arg1, arg2) ->
        let result = FI.div (FI.of_const arg1) (FI.of_const arg2) in
        (FI.leq (FI.of_const (to_float (div Up (of_float Nearest arg1) (of_float Nearest arg2)))) result) &&
        (FI.leq (FI.of_const (to_float (div Down (of_float Nearest arg1) (of_float Nearest arg2)))) result))


  let test () = [
    "test_FI_nan" >:: test_FI_nan;
    "test_FI_nan_unequal_to_itself" >:: test_FI_nan_unequal_to_itself;
    "test_FI_add_specific" >:: test_FI_add_specific;
    "test_FI_sub_specific" >:: test_FI_sub_specific;
    "test_FI_mul_specific" >:: test_FI_mul_specific;
    "test_FI_div_specific" >:: test_FI_div_specific;
    "test_FI_casti2f_specific" >:: test_FI_casti2f_specific;
    "test_FI_castf2i_specific" >:: test_FI_castf2i_specific;
    (* "test_FI_castf2f_specific" >::  *)
    "test_FI_meet_specific" >:: test_FI_meet_specific;
    "test_FI_join_specific" >:: test_FI_join_specific;
    "test_FI_leq_specific" >:: test_FI_leq_specific;
    "test_FI_widen_specific" >:: test_FI_widen_specific;
    "test_FI_narrow_specific" >:: test_FI_narrow_specific;
    "test_FI_ArithmeticOnFloatBot" >:: test_FI_ArithmeticOnFloatBot;

    "test_FI_infinity_add" >:: test_FI_infinity_add;
    "test_FI_infinity_sub" >:: test_FI_infinity_sub;
    "test_FI_infinity_mul" >:: test_FI_infinity_mul;
    "test_FI_infinity_intervals_mul" >:: test_FI_infinity_intervals_mul;
    "test_FI_infinity_div" >:: test_FI_infinity_div;
    "test_FI_infinity_intervals_div" >:: test_FI_infinity_intervals_div;
    "test_FI_infinity_comparisons" >:: test_FI_infinity_comparisons;
    "test_FI_infinity_minmax" >:: test_FI_infinity_minmax;
    "test_FI_infinity_neg" >:: test_FI_infinity_neg;

    "test_FI_minmax_specific" >:: test_FI_minmax_specific;
    "test_FI_classification" >:: test_FI_classification;
    "test_FI_interval_constructors" >:: test_FI_interval_constructors;

    "test_FI_rounding_specific" >:: test_FI_rounding_specific;
    "test_FI_rounding_special" >:: test_FI_rounding_special;
    "test_FI_inverse_rounding" >:: test_FI_inverse_rounding;
    "test_FI_inverse_rounding_special" >:: test_FI_inverse_rounding_special;
    "test_FI_fabs" >:: test_FI_fabs;
    "test_FI_inv_fabs" >:: test_FI_inv_fabs;
  ]

  let test_qcheck () = QCheck_ounit.to_ounit2_test_list [
      test_FI_not_bot;
      test_FI_of_const_not_bot;
      test_FI_div_zero_result_top;
      test_FI_accurate_neg;
      test_FI_lt_xor_ge;
      test_FI_gt_xor_le;
      test_FI_eq_xor_ne;
      test_FI_nan_unequal_to_all;
      test_FI_add;
      test_FI_sub;
      test_FI_mul;
      test_FI_div;
    ]
end

module FloatIntervalTest32 = FloatInterval(CFloat)(FloatDomain.F32Interval)
module FloatIntervalTest64 = FloatInterval(CDouble)(FloatDomain.F64Interval)

let test () =
  "floatDomainTest" >::: [
    "float_interval32" >::: FloatIntervalTest32.test ();
    "float_interval_qcheck32" >::: FloatIntervalTest32.test_qcheck ();
    "float_interval64" >::: FloatIntervalTest64.test ();
    "float_interval_qcheck64" >::: FloatIntervalTest64.test_qcheck ();
  ]
