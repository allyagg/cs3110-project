(* Tests Dynamics construction, rate calculations, transfer and elimination behavior, immutability, and validation. *)
open OUnit2
open Cs3110_project

let assert_float_array ?(tol = 1e-9) expected actual =
  assert_equal ~printer:string_of_int (Array.length expected) (Array.length actual);
  Array.iteri
    (fun i expected ->
      assert_bool
        (Printf.sprintf
           "array[%d]: expected %.12g, got %.12g"
           i expected actual.(i))
        (Float.abs (expected -. actual.(i)) <= tol))
    expected

let tests_for_create_and_rates =
  "create and rates" >::: [
    ("create without compartments" >:: fun _ ->
      assert_raises
        (Invalid_argument "Dynamics.create: need at least one compartment")
        (fun () -> Dynamics.create 0);
      assert_raises
        (Invalid_argument "Dynamics.create: need at least one compartment")
        (fun () -> Dynamics.create (-1)));

    ("zero dynamics leave amounts unchanged" >:: fun _ ->
      let d = Dynamics.create 3 in
      assert_float_array [| 0.; 0.; 0. |]
        (Dynamics.rates d [| 2.; 3.; 5. |]));

    ("rate input dimension mismatch" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics.rates: state dimension mismatch")
        (fun () -> Dynamics.rates d [| 1. |]);
      assert_raises
        (Invalid_argument "Dynamics.rates: state dimension mismatch")
        (fun () -> Dynamics.rates d [| 1.; 2.; 3. |]));

    ("elimination changes the matching compartment" >:: fun _ ->
      let d =
        Dynamics.create 3
        |> Dynamics.add_elimination 1 0.25
      in
      assert_float_array [| 0.; -1.; 0. |]
        (Dynamics.rates d [| 10.; 4.; 7. |]))
  ]

let tests_for_transfer =
  "transfer" >::: [
    ("transfer moves drug between compartments" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
      in
      assert_float_array [| -1.; 1. |]
        (Dynamics.rates d [| 2.; 0. |]));

    ("one-way transfer conserves total amount" >:: fun _ ->
      let d =
        Dynamics.create 3
        |> Dynamics.add_transfer ~from_:0 ~to_:2 0.2
      in
      let rates = Dynamics.rates d [| 10.; 4.; 6. |] in
      assert_float_array [| -2.; 0.; 2. |] rates;
      assert_equal ~printer:string_of_float 0.
        (Array.fold_left ( +. ) 0. rates));

    ("repeated transfers add together" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.3
      in
      assert_float_array [| -5.; 5. |]
        (Dynamics.rates d [| 10.; 0. |]));

    ("bidirectional exchange is computed correctly" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
        |> Dynamics.add_transfer ~from_:1 ~to_:0 0.25
      in
      assert_float_array [| -3.5; 3.5 |]
        (Dynamics.rates d [| 8.; 2. |]));

    ("elimination is additional to exchange" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
        |> Dynamics.add_elimination 0 0.1
      in
      assert_float_array [| -12.; 10. |]
        (Dynamics.rates d [| 20.; 0. |]));

    ("original dynamics remains unchanged" >:: fun _ ->
      let original = Dynamics.create 2 in
      let _ =
        original
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
        |> Dynamics.add_elimination 0 0.1
      in
      assert_float_array [| 0.; 0. |]
        (Dynamics.rates original [| 10.; 4. |]))
  ]

let tests_for_validation =
  "construction validation" >::: [
    ("negative transfer index" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics: compartment index -1 out of range")
        (fun () -> Dynamics.add_transfer ~from_:(-1) ~to_:1 0.5 d);
      assert_raises
        (Invalid_argument "Dynamics: compartment index 2 out of range")
        (fun () -> Dynamics.add_transfer ~from_:0 ~to_:2 0.5 d));

    ("negative elimination index" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics: compartment index -1 out of range")
        (fun () -> Dynamics.add_elimination (-1) 0.5 d);
      assert_raises
        (Invalid_argument "Dynamics: compartment index 2 out of range")
        (fun () -> Dynamics.add_elimination 2 0.5 d));

    ("transfer from equals transfer to" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics.add_transfer: from_ = to_")
        (fun () -> Dynamics.add_transfer ~from_:1 ~to_:1 0.5 d));

    ("invalid transfer rates" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics: transfer rate must be finite and non-negative")
        (fun () -> Dynamics.add_transfer ~from_:0 ~to_:1 (-0.1) d);
      assert_raises
        (Invalid_argument "Dynamics: transfer rate must be finite and non-negative")
        (fun () -> Dynamics.add_transfer ~from_:0 ~to_:1 Float.nan d);
      assert_raises
        (Invalid_argument "Dynamics: transfer rate must be finite and non-negative")
        (fun () -> Dynamics.add_transfer ~from_:0 ~to_:1 Float.infinity d));

    ("invalid elimination rates" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics: elimination rate must be finite and non-negative")
        (fun () -> Dynamics.add_elimination 0 (-0.1) d);
      assert_raises
        (Invalid_argument "Dynamics: elimination rate must be finite and non-negative")
        (fun () -> Dynamics.add_elimination 0 Float.nan d);
      assert_raises
        (Invalid_argument "Dynamics: elimination rate must be finite and non-negative")
        (fun () -> Dynamics.add_elimination 0 Float.infinity d))
  ]

let tests_for_queries =
  "queries" >::: [
    ("size is the number of compartments" >:: fun _ ->
      assert_equal ~printer:string_of_int 4 (Dynamics.size (Dynamics.create 4)));

    ("rate reads the matrix, diagonal includes elimination" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:1 ~to_:0 0.25
        |> Dynamics.add_elimination 1 0.5
      in
      assert_equal ~printer:string_of_float 0.25 (Dynamics.rate 0 1 d);
      assert_equal ~printer:string_of_float (-0.75) (Dynamics.rate 1 1 d);
      assert_equal ~printer:string_of_float 0. (Dynamics.rate 0 0 d);
      assert_equal ~printer:string_of_float 0.5 (Dynamics.elimination 1 d));

    ("rate rejects an out of range index" >:: fun _ ->
      assert_raises
        (Invalid_argument "Dynamics: compartment index 2 out of range")
        (fun () -> Dynamics.rate 0 2 (Dynamics.create 2)));

    ("elimination_rate sums k * amount" >:: fun _ ->
      let d =
        Dynamics.create 3
        |> Dynamics.add_elimination 1 0.5
        |> Dynamics.add_elimination 2 0.1
      in
      assert_equal ~printer:string_of_float 3.
        (Dynamics.elimination_rate d [| 100.; 4.; 10. |]));

    ("mass balance: rates sum to minus elimination_rate" >:: fun _ ->
      let d =
        Dynamics.create 3
        |> Dynamics.add_perfusion ~blood:0 ~organ:1 ~flow:90. ~blood_volume:5.
             ~organ_volume:2. ~kp:3.
        |> Dynamics.add_perfusion ~blood:0 ~organ:2 ~flow:30. ~blood_volume:5.
             ~organ_volume:10. ~kp:0.5
        |> Dynamics.add_elimination 1 0.4
      in
      let amounts = [| 7.; 2.; 5. |] in
      let total = Array.fold_left ( +. ) 0. (Dynamics.rates d amounts) in
      assert_bool "mass balance"
        (Float.abs (total +. Dynamics.elimination_rate d amounts) < 1e-9));

    ("max_stable_step is 1 / fastest outflow" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 2.
        |> Dynamics.add_transfer ~from_:1 ~to_:0 1.
        |> Dynamics.add_elimination 1 3.
      in
      assert_equal ~printer:string_of_float 0.25 (Dynamics.max_stable_step d));

    ("max_stable_step is infinite with no outflow" >:: fun _ ->
      assert_equal Float.infinity (Dynamics.max_stable_step (Dynamics.create 2)))
  ]

let tests_for_perfusion_and_clearance =
  "perfusion and clearance" >::: [
    ("perfusion adds flow / volume rates both ways" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_perfusion ~blood:0 ~organ:1 ~flow:10. ~blood_volume:5.
             ~organ_volume:2. ~kp:4.
      in
      assert_equal ~printer:string_of_float 2. (Dynamics.rate 1 0 d);
      assert_equal ~printer:string_of_float 1.25 (Dynamics.rate 0 1 d));

    ("perfusion is at rest when C_organ = kp * C_blood" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_perfusion ~blood:0 ~organ:1 ~flow:90. ~blood_volume:5.
             ~organ_volume:2. ~kp:3.
      in
      (* C_blood = 1 mg/L and C_organ = 3 mg/L *)
      assert_float_array [| 0.; 0. |] (Dynamics.rates d [| 5.; 6. |]));

    ("zero flow adds no exchange" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_perfusion ~blood:0 ~organ:1 ~flow:0. ~blood_volume:5.
             ~organ_volume:2. ~kp:3.
      in
      assert_float_array [| 0.; 0. |] (Dynamics.rates d [| 5.; 1. |]));

    ("clearance divides by organ volume times kp" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_clearance ~organ:1 ~clearance:12. ~organ_volume:2. ~kp:3.
      in
      assert_equal ~printer:string_of_float 2. (Dynamics.elimination 1 d));

    ("perfusion validation" >:: fun _ ->
      let d = Dynamics.create 2 in
      let perfuse ?(blood = 0) ?(flow = 1.) ?(bv = 1.) ?(ov = 1.) ?(kp = 1.) () =
        Dynamics.add_perfusion ~blood ~organ:1 ~flow ~blood_volume:bv
          ~organ_volume:ov ~kp d
      in
      assert_raises
        (Invalid_argument "Dynamics.add_perfusion: blood = organ")
        (fun () -> perfuse ~blood:1 ());
      assert_raises
        (Invalid_argument "Dynamics: flow must be finite and non-negative")
        (fun () -> perfuse ~flow:(-1.) ());
      assert_raises
        (Invalid_argument "Dynamics: blood volume must be positive and finite")
        (fun () -> perfuse ~bv:0. ());
      assert_raises
        (Invalid_argument "Dynamics: organ volume must be positive and finite")
        (fun () -> perfuse ~ov:Float.nan ());
      assert_raises
        (Invalid_argument
           "Dynamics: partition coefficient must be positive and finite")
        (fun () -> perfuse ~kp:0. ()));

    ("clearance validation" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics: clearance must be finite and non-negative")
        (fun () ->
          Dynamics.add_clearance ~organ:1 ~clearance:(-1.) ~organ_volume:1.
            ~kp:1. d))
  ]

let tests = "dynamics test suite" >::: [
  tests_for_create_and_rates;
  tests_for_transfer;
  tests_for_validation;
  tests_for_queries;
  tests_for_perfusion_and_clearance
]

let _ = run_test_tt_main tests
