(* Tests Rdkit.log_p's handling of each outcome of the Python process. A small
   shell script stands in for python3, so these tests do not need RDKit. *)
open OUnit2
open Cs3110_project

(* [with_script body f] writes [body] to a temporary script and passes its path
   to [f]. The script is run by /bin/sh with the SMILES string as $1. *)
let with_script body f =
  let path = Filename.temp_file "fake_rdkit" ".sh" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      let oc = open_out path in
      Fun.protect
        ~finally:(fun () -> close_out oc)
        (fun () -> output_string oc body);
      f path)

(* Runs [Rdkit.log_p] with /bin/sh as the interpreter. *)
let run_with body =
  with_script body (fun script ->
      Rdkit.log_p ~python:"/bin/sh" ~script ~smiles:"CCO")

let assert_error expected result =
  match result with
  | Ok value -> assert_failure (Printf.sprintf "expected Error, got Ok %g" value)
  | Error message -> assert_equal ~printer:Fun.id expected message

let tests =
  "Rdkit.log_p"
  >::: [
         ( "a numeric result is returned as logP" >:: fun _ ->
           match run_with "echo 1.25\n" with
           | Ok value -> assert_equal ~printer:string_of_float 1.25 value
           | Error message -> assert_failure message );
         ( "a negative result is accepted" >:: fun _ ->
           match run_with "echo -3.5\n" with
           | Ok value -> assert_equal ~printer:string_of_float (-3.5) value
           | Error message -> assert_failure message );
         ( "exit code 10 means the SMILES is invalid" >:: fun _ ->
           assert_error "Invalid drug SMILES" (run_with "exit 10\n") );
         ( "other nonzero exits report a failed calculation" >:: fun _ ->
           assert_error "RDKit failed to calculate logP"
             (run_with "exit 1\n") );
         ( "non-numeric output is rejected" >:: fun _ ->
           assert_error "RDKit returned an invalid logP value"
             (run_with "echo not-a-number\n") );
         ( "non-finite output is rejected" >:: fun _ ->
           assert_error "RDKit returned an invalid logP value"
             (run_with "echo inf\n") );
         ( "a missing interpreter is reported as an error" >:: fun _ ->
           with_script "echo 1\n" (fun script ->
               match
                 Rdkit.log_p ~python:"/no/such/python-interpreter" ~script
                   ~smiles:"CCO"
               with
               | Ok _ -> assert_failure "expected Error"
               | Error _ -> ()) );
       ]

let _ = run_test_tt_main tests
