(** AI was used to aid in test generation, however each test's behavior was
    manually traced by me to make sure the expedcted and actual behavior align.
    This is in accordance to our team's AI usage policy. *)

(** As the backup owner for state, I noticed there was not a test suite for its
    expected behavior. So, I made this one.*)

open OUnit2
open Cs3110_project

let assert_float expected actual =
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 1e-9)
    ~printer:string_of_float expected actual

let assert_invalid_arg f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> assert_failure "Expected Invalid_argument"

let initial_state () =
  State.create ~names:[ "blood"; "liver" ] ~volumes:[ 5.; 2. ] [ 20.; 4. ]

let test_create _ =
  let state = initial_state () in
  assert_equal [ "blood"; "liver" ] (State.names state);
  assert_equal 2 (State.size state);
  assert_equal [| 20.; 4. |] (State.amounts state);
  assert_float 0. (State.time state);
  assert_float 0. (State.eliminated state)

let test_index_of _ =
  let state = initial_state () in
  assert_equal 0 (State.index_of "blood" state);
  assert_equal 1 (State.index_of "liver" state);
  assert_raises Not_found (fun () -> ignore (State.index_of "kidneys" state))

let test_concentrations _ =
  (* Blood: 20 mg / 5 L. Liver: 4 mg / 2 L. *)
  assert_equal [| 4.; 2. |] (State.concentrations (initial_state ()))

let test_update _ =
  let before = initial_state () in
  let after = State.update ~time:0.5 ~eliminated:3. [| 15.; 6. |] before in
  assert_float 0.5 (State.time after);
  assert_float 3. (State.eliminated after);
  assert_equal [ "blood"; "liver" ] (State.names after);
  assert_equal [| 15.; 6. |] (State.amounts after);
  assert_equal [| 3.; 3. |] (State.concentrations after);
  assert_float 21. (State.total_in_body after);
  assert_float 24. (State.total_mass after);
  assert_equal [| 20.; 4. |] (State.amounts before);
  assert_float 0. (State.time before)

let test_update_copies_input _ =
  let input = [| 15.; 6. |] in
  let state = State.update ~time:0.5 ~eliminated:3. input (initial_state ()) in
  input.(0) <- 0.;
  assert_equal [| 15.; 6. |] (State.amounts state)

let test_amounts_returns_copy _ =
  let state = initial_state () in
  let amounts = State.amounts state in
  amounts.(0) <- 0.;
  assert_equal [| 20.; 4. |] (State.amounts state)

let test_invalid_compartments _ =
  assert_invalid_arg (fun () -> State.create ~names:[] ~volumes:[] []);
  assert_invalid_arg (fun () ->
      State.create ~names:[ "blood" ] ~volumes:[] [ 20. ]);
  assert_invalid_arg (fun () ->
      State.create ~names:[ "blood" ] ~volumes:[ 5. ] []);
  assert_invalid_arg (fun () ->
      State.create ~names:[ "blood"; "blood" ] ~volumes:[ 5.; 2. ] [ 20.; 4. ])

let test_invalid_volumes_and_amounts _ =
  List.iter
    (fun volume ->
      assert_invalid_arg (fun () ->
          State.create ~names:[ "blood" ] ~volumes:[ volume ] [ 20. ]))
    [ 0.; -1.; infinity; nan ];
  List.iter
    (fun amount ->
      assert_invalid_arg (fun () ->
          State.create ~names:[ "blood" ] ~volumes:[ 5. ] [ amount ]))
    [ -1.; infinity; nan ]

(** Checks that zero is a valid amount: compartments may start with no
    drug. *)
let test_zero_amount _ =
  let state = State.create ~names:[ "blood" ] ~volumes:[ 5. ] [ 0. ] in
  assert_float 0. (State.total_in_body state)

let test_update_wrong_length _ =
  assert_invalid_arg (fun () ->
      State.update ~time:0.5 ~eliminated:0. [| 20. |] (initial_state ()))

let () =
  run_test_tt_main
    ("State"
    >::: [
           "create initializes a snapshot" >:: test_create;
           "index_of finds a compartment by name" >:: test_index_of;
           "concentrations divide amounts by volumes" >:: test_concentrations;
           "update records a new snapshot and accounts for mass" >:: test_update;
           "update copies the input array" >:: test_update_copies_input;
           "amounts returns a copy" >:: test_amounts_returns_copy;
           "create rejects invalid compartment lists"
           >:: test_invalid_compartments;
           "create rejects invalid volumes and amounts"
           >:: test_invalid_volumes_and_amounts;
           "create accepts a zero amount" >:: test_zero_amount;
           "create rejects an empty compartment list" >:: (fun _ ->
             assert_bool "raises"
               (try ignore (State.create ~names:[] ~volumes:[] []); false
                with Invalid_argument _ -> true));
           "create rejects duplicate compartment names" >:: (fun _ ->
             assert_bool "raises"
               (try
                  ignore
                    (State.create ~names:[ "a"; "a" ] ~volumes:[ 1.; 1. ]
                       [ 1.; 1. ]);
                  false
                with Invalid_argument _ -> true));
           "update rejects an array of the wrong length"
           >:: test_update_wrong_length;
         ])
