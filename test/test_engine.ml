(* Tests Engine rate delegation, Euler stepping, trajectory generation, and input validation. *)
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

let tests_for_rates =
  "engine rates" >::: [
    ("rates delegates to dynamics" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
      in
      assert_float_array [| -5.; 5. |]
        (Engine.rates d [| 10.; 0. |]));

    ("rates preserves dimension mismatch validation" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_raises
        (Invalid_argument "Dynamics.rates: state dimension mismatch")
        (fun () -> Engine.rates d [| 10. |]))
  ]

let tests_for_step =
  "Euler step" >::: [
    ("step applies an explicit Euler update" >:: fun _ ->
      let d =
        Dynamics.create 2
        |> Dynamics.add_transfer ~from_:0 ~to_:1 0.5
      in
      assert_float_array [| 7.5; 2.5 |]
        (Engine.step d [| 10.; 0. |] 0.5));

    ("step with no dynamics returns the same amounts" >:: fun _ ->
      let d = Dynamics.create 2 in
      assert_float_array [| 10.; 4. |]
        (Engine.step d [| 10.; 4. |] 1.));

    ("step does not mutate its input amounts" >:: fun _ ->
      let d =
        Dynamics.create 1
        |> Dynamics.add_elimination 0 0.25
      in
      let amounts = [| 8. |] in
      let next = Engine.step d amounts 2. in
      assert_float_array [| 4. |] next;
      assert_float_array [| 8. |] amounts);

    ("step rejects invalid timesteps" >:: fun _ ->
      let d = Dynamics.create 1 in
      assert_raises
        (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step d [| 1. |] 0.);
      assert_raises
        (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step d [| 1. |] (-0.1));
      assert_raises
        (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step d [| 1. |] Float.infinity);
      assert_raises
        (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step d [| 1. |] Float.nan))
  ]

let tests_for_run =
  "trajectory run" >::: [
    ("run includes initial and final states" >:: fun _ ->
      let d = Dynamics.create 1 in
      let trajectory = Engine.run d [| 10. |] 1. 0.25 in
      assert_equal 5 (List.length trajectory);
      assert_equal ~printer:string_of_float 0.
        (fst (List.hd trajectory));
      assert_float_array [| 10. |] (snd (List.hd trajectory));
      assert_equal ~printer:string_of_float 1.
        (fst (List.hd (List.rev trajectory)));
      assert_float_array [| 10. |] (snd (List.hd (List.rev trajectory))));

    ("run uses a final partial timestep" >:: fun _ ->
      let d =
        Dynamics.create 1
        |> Dynamics.add_elimination 0 1.
      in
      let trajectory = Engine.run d [| 8. |] 1. 0.3 in
      assert_float_array [| 8. |] (snd (List.hd trajectory));
      assert_equal ~printer:string_of_float 1.
        (fst (List.hd (List.rev trajectory)));
      assert_float_array [| 2.4696 |] (snd (List.hd (List.rev trajectory))));

    ("run does not mutate initial amounts" >:: fun _ ->
      let d =
        Dynamics.create 1
        |> Dynamics.add_elimination 0 0.5
      in
      let initial = [| 6. |] in
      let _ = Engine.run d initial 1. 0.5 in
      assert_float_array [| 6. |] initial);

    ("run rejects an invalid duration" >:: fun _ ->
      let d = Dynamics.create 1 in
      assert_raises
        (Invalid_argument "Engine.run: duration must be nonnegative and finite")
        (fun () -> Engine.run d [| 1. |] (-1.) 0.1);
      assert_raises
        (Invalid_argument "Engine.run: duration must be nonnegative and finite")
        (fun () -> Engine.run d [| 1. |] Float.infinity 0.1);
      assert_raises
        (Invalid_argument "Engine.run: duration must be nonnegative and finite")
        (fun () -> Engine.run d [| 1. |] Float.nan 0.1));

    ("run rejects an invalid timestep" >:: fun _ ->
      let d = Dynamics.create 1 in
      assert_raises
        (Invalid_argument "Engine.run: timestep must be positive and finite")
        (fun () -> Engine.run d [| 1. |] 1. 0.);
      assert_raises
        (Invalid_argument "Engine.run: timestep must be positive and finite")
        (fun () -> Engine.run d [| 1. |] 1. Float.infinity);
      assert_raises
        (Invalid_argument "Engine.run: timestep must be positive and finite")
        (fun () -> Engine.run d [| 1. |] 1. Float.nan));

    ("run rejects too many steps" >:: fun _ ->
      let d = Dynamics.create 1 in
      assert_raises
        (Invalid_argument "Engine.run: too many simulation steps")
        (fun () -> Engine.run d [| 1. |] 100001. 1.))
  ]

let tests_for_run_states =
  "Engine State integration" >::: [
    ("run_states returns snapshots and tracks elimination" >:: fun _ ->
      let d =
        Dynamics.create 1
        |> Dynamics.add_elimination 0 0.5
      in
      let state =
        State.create ~names:[ "blood" ] ~volumes:[ 10. ] [ 100. ]
      in
      let states = Engine.run_states d state 1. 0.5 in
      let initial = List.hd states in
      let final_state = List.hd (List.rev states) in
      assert_float_array [| 100. |] (State.amounts initial);
      assert_float_array [| 56.25 |] (State.amounts final_state);
      assert_equal ~printer:string_of_float 43.75 (State.eliminated final_state);
      assert_equal ~printer:string_of_float 100. (State.total_mass final_state));

    ("run_states preserves State compartment names and volumes" >:: fun _ ->
      let d = Dynamics.create 2 in
      let state =
        State.create
          ~names:[ "blood"; "liver" ]
          ~volumes:[ 5.; 2. ]
          [ 10.; 4. ]
      in
      let states = Engine.run_states d state 0.5 0.25 in
      let final_state = List.hd (List.rev states) in
      assert_equal [ "blood"; "liver" ] (State.names final_state);
      assert_equal 2 (State.size final_state);
      assert_float_array [| 10.; 4. |] (State.amounts final_state));

    (* Hand-calculated values for a single compartment with elimination.
       With k = 0.5/h and dt = 0.5 h, each Euler step multiplies the
       amount by 0.75. *)
    ("hand-checked one-compartment elimination (Case A)" >:: fun _ ->
      let s0 = State.create ~names:[ "blood" ] ~volumes:[ 10. ] [ 100. ] in
      let d = Dynamics.create 1 |> Dynamics.add_elimination 0 0.5 in
      let states = Engine.run_states d s0 2. 0.5 in
      assert_float_array [| 100.; 75.; 56.25; 42.1875; 31.640625 |]
        (Array.of_list (List.map (fun s -> (State.amounts s).(0)) states));
      assert_float_array [| 10.; 7.5; 5.625; 4.21875; 3.1640625 |]
        (Array.of_list
           (List.map (fun s -> (State.concentrations s).(0)) states));
      assert_float_array [| 0.; 0.5; 1.; 1.5; 2. |]
        (Array.of_list (List.map State.time states)));

    (* Without elimination, transfers between compartments must not change
       the total amount in the body, at every step of a 24-hour run. *)
    ("transfers alone conserve total mass at every step" >:: fun _ ->
      let s0 =
        State.create
          ~names:[ "blood"; "liver"; "kidney"; "rest" ]
          ~volumes:[ 5.; 1.8; 0.3; 60. ]
          [ 100.; 0.; 0.; 0. ]
      in
      let d =
        Dynamics.create 4
        |> Dynamics.add_transfer ~from_:0 ~to_:1 1.5
        |> Dynamics.add_transfer ~from_:1 ~to_:0 0.8
        |> Dynamics.add_transfer ~from_:0 ~to_:2 2.0
        |> Dynamics.add_transfer ~from_:2 ~to_:0 1.1
        |> Dynamics.add_transfer ~from_:0 ~to_:3 0.4
        |> Dynamics.add_transfer ~from_:3 ~to_:0 0.05
      in
      List.iter
        (fun s ->
          assert_bool
            (Printf.sprintf "mass not conserved at t = %g" (State.time s))
            (Float.abs (State.total_mass s -. 100.) <= 1e-9))
        (Engine.run_states d s0 24. 0.01))
  ]

(* Inputs that must be rejected before any arithmetic is done. *)
let tests_for_invalid_inputs =
  "invalid inputs" >::: [
    "rates rejects a negative amount" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.rates: amounts must be finite and non-negative")
        (fun () -> Engine.rates (Dynamics.create 2) [| 1.; -0.5 |]));
    "rates rejects a NaN amount" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.rates: amounts must be finite and non-negative")
        (fun () -> Engine.rates (Dynamics.create 2) [| nan; 1. |]));
    "step rejects a NaN timestep" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step (Dynamics.create 1) [| 1. |] nan));
    "step rejects an infinite timestep" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.step: timestep must be positive and finite")
        (fun () -> Engine.step (Dynamics.create 1) [| 1. |] infinity));
    "run rejects an infinite duration" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.run: duration must be nonnegative and finite")
        (fun () -> Engine.run (Dynamics.create 1) [| 1. |] infinity 0.1));
    "run rejects a NaN timestep" >:: (fun _ ->
      assert_raises (Invalid_argument "Engine.run: timestep must be positive and finite")
        (fun () -> Engine.run (Dynamics.create 1) [| 1. |] 1. nan));
    "run_states rejects a State and Dynamics of different sizes" >:: (fun _ ->
      let s0 = State.create ~names:[ "a"; "b" ] ~volumes:[ 1.; 1. ] [ 1.; 1. ] in
      assert_raises (Invalid_argument "Engine.run_states: State and Dynamics sizes differ")
        (fun () -> Engine.run_states (Dynamics.create 3) s0 1. 0.1));
  ]

let tests = "engine test suite" >::: [
  tests_for_rates;
  tests_for_step;
  tests_for_run;
  tests_for_run_states;
  tests_for_invalid_inputs;
]

let _ = run_test_tt_main tests
