(** AI was used to aid in test generation, however each test's behavior was
    manually traced by me to make sure the expedcted and actual behavior align.
    This is in accordance to our team's AI usage policy. *)

(** As the backup owner for state, I noticed there was not a test suite for its
    expected behavior. So, I made this one.*)

open OUnit2
open Cs3110_project

let assert_invalid_arg f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> assert_failure "Expected Invalid_argument"

let initial_state () =
  State.create ~names:[ "blood"; "liver" ] ~volumes:[ 5.; 2. ] [ 20.; 4. ]

let example_states () =
  let first = initial_state () in
  let second = State.update ~time:0.5 ~eliminated:3. [| 15.; 6. |] first in
  let last = State.update ~time:1. ~eliminated:6. [| 10.; 8. |] second in
  [ first; second; last ]

let test_accessors _ =
  let series = Data.of_states (example_states ()) in
  assert_equal 3 (Data.length series);
  assert_equal [ 0.; 0.5; 1. ] (Data.times series);
  assert_equal
    [ [| 20.; 4. |]; [| 15.; 6. |]; [| 10.; 8. |] ]
    (List.map State.amounts (Data.states series));
  let last = Data.final series in
  assert_equal 1. (State.time last);
  assert_equal [| 10.; 8. |] (State.amounts last)

let test_single_state _ =
  let series = Data.of_states [ initial_state () ] in
  assert_equal 1 (Data.length series);
  assert_equal [ 0. ] (Data.times series);
  assert_equal [| 20.; 4. |] (State.amounts (Data.final series))

let test_amounts_of _ =
  let series = Data.of_states (example_states ()) in
  assert_equal [ 20.; 15.; 10. ] (Data.amounts_of "blood" series);
  assert_equal [ 4.; 6.; 8. ] (Data.amounts_of "liver" series);
  assert_raises Not_found (fun () -> ignore (Data.amounts_of "kidneys" series))

let test_empty_series _ = assert_invalid_arg (fun () -> Data.of_states [])

let test_decreasing_times _ =
  assert_invalid_arg (fun () -> Data.of_states (List.rev (example_states ())))

let test_equal_times _ =
  let first = initial_state () in
  let second = State.update ~time:0. ~eliminated:0. [| 18.; 6. |] first in
  let series = Data.of_states [ first; second ] in
  assert_equal [ 0.; 0. ] (Data.times series);
  assert_equal [ 20.; 18. ] (Data.amounts_of "blood" series)

let test_different_compartments _ =
  let first = initial_state () in
  let other =
    State.create ~names:[ "blood"; "kidneys" ] ~volumes:[ 5.; 2. ] [ 20.; 4. ]
  in
  assert_invalid_arg (fun () -> Data.of_states [ first; other ])

let test_to_csv _ =
  let series = Data.of_states (example_states ()) in
  let lines = Data.to_csv series |> String.trim |> String.split_on_char '\n' in
  match lines with
  | header :: rows ->
      assert_equal ~printer:Fun.id
        "time,blood_mg,liver_mg,blood_mg_per_l,liver_mg_per_l,eliminated_mg"
        header;
      let values =
        List.map
          (fun row -> List.map float_of_string (String.split_on_char ',' row))
          rows
      in
      assert_equal
        [
          [ 0.; 20.; 4.; 4.; 2.; 0. ];
          [ 0.5; 15.; 6.; 3.; 3.; 3. ];
          [ 1.; 10.; 8.; 2.; 4.; 6. ];
        ]
        values
  | [] -> assert_failure "Expected a CSV header"

let test_save_csv_replaces_file _ =
  let path = Filename.temp_file "data_test" ".csv" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      let longer_series = Data.of_states (example_states ()) in
      let shorter_series = Data.of_states [ initial_state () ] in
      Data.save_csv path longer_series;
      assert_equal ~printer:Fun.id
        (Data.to_csv longer_series)
        (In_channel.with_open_bin path In_channel.input_all);
      Data.save_csv path shorter_series;
      assert_equal ~printer:Fun.id
        (Data.to_csv shorter_series)
        (In_channel.with_open_bin path In_channel.input_all))

(** [assert_float expected actual] checks that [actual] is within [1e-9] of
    [expected]. *)
let assert_float expected actual =
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 1e-9)
    ~printer:string_of_float expected actual

(** [peak_state ()] is a two-compartment state at time 0: 100 mg in blood
    (5 L) and none in liver (2 L). *)
let peak_state () =
  State.create ~names:[ "blood"; "liver" ] ~volumes:[ 5.; 2. ] [ 100.; 0. ]

(** [peak_series ()] is [peak_state ()] followed by a state one hour later
    with 60 mg in blood and 30 mg in liver, so concentrations are blood
    20 -> 12 mg/L and liver 0 -> 15 mg/L. *)
let peak_series () =
  let s0 = peak_state () in
  Data.of_states
    [ s0; State.update ~time:1. ~eliminated:10. [| 60.; 30. |] s0 ]

(** Checks [Data.concentrations_of] on [peak_series ()]. *)
let test_concentrations_of _ =
  assert_equal [ 20.; 12. ] (Data.concentrations_of "blood" (peak_series ()));
  assert_equal [ 0.; 15. ] (Data.concentrations_of "liver" (peak_series ()));
  assert_raises Not_found (fun () ->
      Data.concentrations_of "kidney" (peak_series ()))

(** Checks [Data.peak]: blood peaks at the dose (t = 0); liver peaks after
    uptake. *)
let test_peak _ =
  let tmax, cmax = Data.peak "blood" (peak_series ()) in
  assert_float 0. tmax;
  assert_float 20. cmax;
  let tmax, cmax = Data.peak "liver" (peak_series ()) in
  assert_float 1. tmax;
  assert_float 15. cmax;
  assert_raises Not_found (fun () -> Data.peak "kidney" (peak_series ()))

(** Checks that when the maximum repeats, [Data.peak] gives the first time it
    is reached. *)
let test_peak_tie _ =
  let s0 = peak_state () in
  let series =
    Data.of_states
      [
        s0;
        State.update ~time:1. ~eliminated:0. [| 50.; 30. |] s0;
        State.update ~time:2. ~eliminated:0. [| 50.; 30. |] s0;
      ]
  in
  let tmax, cmax = Data.peak "liver" series in
  assert_float 1. tmax;
  assert_float 15. cmax

(** Checks one-compartment decay from the MS2 validation plan: the peak is the
    initial concentration C0 = 100 / 5 = 20 mg/L at t = 0. *)
let test_peak_decay _ =
  let s0 = State.create ~names:[ "blood" ] ~volumes:[ 5. ] [ 100. ] in
  let d = Dynamics.create 1 |> Dynamics.add_elimination 0 0.5 in
  let series = Data.of_states (Engine.run_states d s0 10. 0.1) in
  let tmax, cmax = Data.peak "blood" series in
  assert_float 0. tmax;
  assert_float 20. cmax

(** Checks that [Data.summary_csv] has one row per compartment, in
    compartment order. *)
let test_summary_csv _ =
  assert_equal ~printer:Fun.id
    "compartment,tmax_h,cmax_mg_per_l\nblood,0,20\nliver,1,15\n"
    (Data.summary_csv (peak_series ()))

let () =
  run_test_tt_main
    ("Data"
    >::: [
           "accessors preserve snapshot order" >:: test_accessors;
           "a series can contain one snapshot" >:: test_single_state;
           "amounts_of looks up compartments by name" >:: test_amounts_of;
           "of_states rejects an empty series" >:: test_empty_series;
           "of_states rejects decreasing times" >:: test_decreasing_times;
           "of_states accepts equal times" >:: test_equal_times;
           "of_states rejects different compartment names"
           >:: test_different_compartments;
           "to_csv exports the header and every snapshot" >:: test_to_csv;
           "save_csv replaces existing contents" >:: test_save_csv_replaces_file;
           "concentrations_of picks one compartment over time"
           >:: test_concentrations_of;
           "peak gives (tmax, cmax) per compartment" >:: test_peak;
           "peak keeps the earliest time on a tie" >:: test_peak_tie;
           "peak of one-compartment decay is C0 at t = 0" >:: test_peak_decay;
           "summary_csv lists each compartment's peak" >:: test_summary_csv;
         ])
