(* Tests form validation in Gui_to_backend.of_fields and form decoding in
   Gui_server.decode_form. *)
open OUnit2

let valid_fields =
  [
    ("dose", "100");
    ("drug-smiles", "CCO");
    ("duration", "24");
    ("step", "0.002");
    ("patient-heart-rate", "70");
    ("patient-height", "1.75");
    ("patient-weight", "70");
    ("patient-sex", "M");
    ("patient-age", "40");
  ]

(* [valid_fields] with one field replaced. *)
let with_field id value = (id, value) :: List.remove_assoc id valid_fields

(* [valid_fields] with several fields replaced. *)
let with_fields changes =
  changes
  @ List.filter (fun (id, _) -> not (List.mem_assoc id changes)) valid_fields

(* [valid_fields] with one field removed. *)
let without_field id = List.remove_assoc id valid_fields

let ok_of fields =
  match Gui_to_backend.of_fields fields with
  | Ok config -> config
  | Error message -> assert_failure ("expected Ok, got: " ^ message)

let error_of fields =
  match Gui_to_backend.of_fields fields with
  | Ok _ -> assert_failure "expected Error, got Ok"
  | Error message -> message

let assert_error expected fields =
  assert_equal ~printer:Fun.id expected (error_of fields)

let of_fields_tests =
  [
    "valid fields are parsed" >:: (fun _ ->
      let c = ok_of valid_fields in
      assert_equal ~printer:string_of_float 100. c.Gui_to_backend.dose_mg;
      assert_equal ~printer:Fun.id "CCO" c.Gui_to_backend.drug_SMILES;
      assert_equal ~printer:string_of_float 24. c.Gui_to_backend.duration_h;
      assert_equal ~printer:string_of_float 40.
        c.Gui_to_backend.patient_age_years;
      assert_equal ~printer:Fun.id "M" c.Gui_to_backend.patient_sex);
    (* Each missing field is reported by name. *)
    "missing dose is reported" >:: (fun _ ->
      assert_error "Dose is required." (without_field "dose"));
    "missing SMILES is reported" >:: (fun _ ->
      assert_error "Drug SMILES is required." (without_field "drug-smiles"));
    "missing sex is reported" >:: (fun _ ->
      assert_error "Patient sex is required." (without_field "patient-sex"));
    (* A blank or whitespace-only field counts as missing. *)
    "blank field counts as missing" >:: (fun _ ->
      assert_error "Weight is required." (with_field "patient-weight" "   "));
    (* Values are trimmed before parsing. *)
    "surrounding spaces are trimmed" >:: (fun _ ->
      let c = ok_of (with_field "dose" "  42  ") in
      assert_equal ~printer:string_of_float 42. c.Gui_to_backend.dose_mg);
    "non-numeric value is reported" >:: (fun _ ->
      assert_error "Duration must be a finite number."
        (with_field "duration" "abc"));
    (* float_of_string accepts "inf" and "nan", so they must be rejected. *)
    "infinite value is reported" >:: (fun _ ->
      assert_error "Dose must be a finite number." (with_field "dose" "inf"));
    "NaN value is reported" >:: (fun _ ->
      assert_error "Dose must be a finite number." (with_field "dose" "nan"));
    (* Sex is trimmed and uppercased before the M/F/X check. *)
    "lowercase sex is normalized" >:: (fun _ ->
      let c = ok_of (with_field "patient-sex" "f") in
      assert_equal ~printer:Fun.id "F" c.Gui_to_backend.patient_sex);
    "padded lowercase x is normalized" >:: (fun _ ->
      let c = ok_of (with_field "patient-sex" " x ") in
      assert_equal ~printer:Fun.id "X" c.Gui_to_backend.patient_sex);
    "invalid sex is reported" >:: (fun _ ->
      assert_error "Patient sex must be M, F, or X."
        (with_field "patient-sex" "Q"));
    (* Errors are reported in this order: parsing, then dose and clearance,
       then positive values, then step versus duration, then sex. When two
       problems exist, the earlier one in that order is returned. *)
    "first validation error is returned" >:: (fun _ ->
      assert_error "Dose must be zero or greater."
        (with_fields [ ("patient-sex", "Q"); ("dose", "-1") ]);
      assert_error "Time step cannot exceed duration."
        (with_fields [ ("patient-sex", "Q"); ("step", "30") ]);
      assert_error "Heart rate must be positive."
        (with_fields [ ("patient-heart-rate", "0"); ("patient-sex", "Q") ]));
    "negative dose is rejected" >:: (fun _ ->
      assert_error "Dose must be zero or greater." (with_field "dose" "-5"));
    "zero dose is accepted" >:: (fun _ ->
      ignore (ok_of (with_field "dose" "0")));
    "missing age is reported" >:: (fun _ ->
      assert_error "Age is required." (without_field "patient-age"));
    "zero age is rejected" >:: (fun _ ->
      assert_error "Age must be positive." (with_field "patient-age" "0"));
    "age of 140 or more is rejected" >:: (fun _ ->
      assert_error "Age must be less than 140 years."
        (with_field "patient-age" "140"));
    "height in centimeters is rejected with a hint" >:: (fun _ ->
      assert_error
        "Height is in meters, not centimeters: for 175 cm, enter 1.75."
        (with_field "patient-height" "175"));
    "height of 3 m is accepted" >:: (fun _ ->
      ignore (ok_of (with_field "patient-height" "3")));
    "clearance fields are no longer required" >:: (fun _ ->
      ignore (ok_of valid_fields));
    "zero heart rate is rejected" >:: (fun _ ->
      assert_error "Heart rate must be positive."
        (with_field "patient-heart-rate" "0"));
    "zero duration is rejected" >:: (fun _ ->
      assert_error "Duration must be positive." (with_field "duration" "0"));
    "step longer than duration is rejected" >:: (fun _ ->
      assert_error "Time step cannot exceed duration."
        (with_field "step" "25"));
    "too many steps are rejected" >:: (fun _ ->
      assert_error "Choose settings with at most 100,000 steps."
        (with_field "step" "0.0001"));
  ]

(* Decoding tests *)

let raises_invalid f =
  match f () with
  | _ -> assert_failure "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

let decode_tests =
  [
    "plus signs become spaces" >:: (fun _ ->
      assert_equal ~printer:Fun.id "a b"
        (snd (List.hd (Gui_server.decode_form "k=a+b"))));
    "%XX escapes are decoded" >:: (fun _ ->
      assert_equal ~printer:Fun.id "c+d"
        (snd (List.hd (Gui_server.decode_form "k=c%2Bd"))));
    "uppercase and lowercase hex digits both decode" >:: (fun _ ->
      assert_equal ~printer:Fun.id "!~"
        (snd (List.hd (Gui_server.decode_form "k=%21%7e"))));
    "encoded SMILES is recovered" >:: (fun _ ->
      assert_equal ~printer:Fun.id "CC(=O)O"
        (snd (List.hd (Gui_server.decode_form "s=CC%28%3DO%29O"))));
    "pairs are split on & and =" >:: (fun _ ->
      assert_equal ~printer:(fun l -> String.concat ";" (List.map fst l))
        [ ("x", "1"); ("y", "2") ]
        (Gui_server.decode_form "x=1&y=2"));
    "a key without = has an empty value" >:: (fun _ ->
      assert_equal [ ("flag", "") ] (Gui_server.decode_form "flag"));
    "a value may be empty" >:: (fun _ ->
      assert_equal [ ("k", "") ] (Gui_server.decode_form "k="));
    "invalid hex digit is rejected" >:: (fun _ ->
      raises_invalid (fun () -> Gui_server.decode_form "k=%zz"));
    "escape cut off at end of input is rejected" >:: (fun _ ->
      raises_invalid (fun () -> Gui_server.decode_form "k=%4"));
    "lone percent sign is rejected" >:: (fun _ ->
      raises_invalid (fun () -> Gui_server.decode_form "k=%"));
  ]

(* Server tests *)

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* A request with the given headers and body, in HTTP/1.1 wire format. *)
let request_text meth path headers body =
  Printf.sprintf "%s %s HTTP/1.1\r\n%s\r\n%s" meth path
    (String.concat ""
       (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers))
    body

(* Headers for a run request whose body has the given length. *)
let run_headers body =
  [
    ("x-pbpk-run", "1");
    ("content-length", string_of_int (String.length body));
  ]

(* Feeds [request] to Gui_server.handle and returns the raw response. *)
let serve ~assets ~on_submit request =
  let req_path = Filename.temp_file "request" ".http" in
  let out_path = Filename.temp_file "response" ".http" in
  Fun.protect
    ~finally:(fun () ->
      Sys.remove req_path;
      Sys.remove out_path)
    (fun () ->
      let oc = open_out_bin req_path in
      output_string oc request;
      close_out oc;
      let input = open_in_bin req_path in
      let output = open_out_bin out_path in
      Fun.protect
        ~finally:(fun () ->
          close_in_noerr input;
          close_out_noerr output)
        (fun () -> Gui_server.handle ~assets ~on_submit input output);
      let ic = open_in_bin out_path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () -> really_input_string ic (in_channel_length ic)))

(* Runs [f] with a temporary asset directory containing index.html. *)
let with_assets f =
  let dir = Filename.temp_file "pbpk_assets" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let files =
    [ ("index.html", "<html>home</html>"); ("style.css", "body{}");
      ("main.js", "// js") ]
  in
  List.iter
    (fun (name, body) ->
      let oc = open_out_bin (Filename.concat dir name) in
      output_string oc body;
      close_out oc)
    files;
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun (name, _) -> Sys.remove (Filename.concat dir name)) files;
      Sys.rmdir dir)
    (fun () -> f dir)

(* Every field needed by Gui_to_backend.of_fields, form-encoded. *)
let valid_form =
  "dose=100&drug-smiles=CCO&duration=24&step=0.002&patient-heart-rate=70\
   &patient-height=1.75&patient-weight=70&patient-age=40&patient-sex=M\
   &hepatic-clearance=0&renal-clearance=7.5"

let server_tests =
  [
    ( "GET / serves the page" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> Ok ("", ""))
              (request_text "GET" "/" [] "")
          in
          assert_bool "200" (starts_with resp "HTTP/1.1 200 OK");
          assert_bool "body" (contains resp "<html>home</html>")) );
    ( "style.css and main.js are served with their types" >:: fun _ ->
      with_assets (fun assets ->
          let css =
            serve ~assets ~on_submit:(fun _ -> Ok ("", ""))
              (request_text "GET" "/style.css" [] "")
          in
          let js =
            serve ~assets ~on_submit:(fun _ -> Ok ("", ""))
              (request_text "GET" "/main.js" [] "")
          in
          assert_bool "css type" (contains css "Content-Type: text/css");
          assert_bool "js type"
            (contains js "Content-Type: application/javascript")) );
    ( "a header line without a colon is rejected" >:: fun _ ->
      with_assets (fun assets ->
          assert_raises (Invalid_argument "Invalid request header.") (fun () ->
              serve ~assets ~on_submit:(fun _ -> Ok ("", ""))
                "GET / HTTP/1.1\r\nnot-a-header\r\n\r\n")) );
    ( "a run without a content length is rejected" >:: fun _ ->
      with_assets (fun assets ->
          assert_raises (Invalid_argument "Missing form length.") (fun () ->
              serve ~assets ~on_submit:(fun _ -> Ok ("", ""))
                (request_text "POST" "/run" [ ("x-pbpk-run", "1") ] valid_form))) );
    ( "an unknown path returns 404" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> Ok ("", ""))
              (request_text "GET" "/missing" [] "")
          in
          assert_bool "404" (starts_with resp "HTTP/1.1 404")) );
    ( "an unsupported method returns 405" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> Ok ("", ""))
              (request_text "PUT" "/" [] "")
          in
          assert_bool "405" (starts_with resp "HTTP/1.1 405")) );
    ( "a run without the custom header is forbidden" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> failwith "must not run")
              (request_text "POST" "/run"
                 [ ("content-length", string_of_int (String.length valid_form)) ]
                 valid_form)
          in
          assert_bool "403" (starts_with resp "HTTP/1.1 403")) );
    ( "a non-numeric content length raises" >:: fun _ ->
      with_assets (fun assets ->
          assert_raises (Invalid_argument "Invalid form length.") (fun () ->
              serve ~assets
                ~on_submit:(fun _ -> Ok ("", ""))
                (request_text "POST" "/run"
                   [ ("x-pbpk-run", "1"); ("content-length", "abc") ]
                   valid_form)) ) );
    ( "invalid form fields return 400 without running" >:: fun _ ->
      with_assets (fun assets ->
          let body = "dose=100" in
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> failwith "must not run")
              (request_text "POST" "/run" (run_headers body) body)
          in
          assert_bool "400" (starts_with resp "HTTP/1.1 400")) );
    ( "a valid run returns the summary and results" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> Ok ("Logp: 1.31", "RESULTS"))
              (request_text "POST" "/run" (run_headers valid_form) valid_form)
          in
          assert_bool "200" (starts_with resp "HTTP/1.1 200 OK");
          assert_bool "summary" (contains resp "Drug SMILES: CCO");
          assert_bool "notes" (contains resp "Logp: 1.31");
          assert_bool "results" (contains resp "\n---\nRESULTS")) );
    ( "a simulation error is returned as 400" >:: fun _ ->
      with_assets (fun assets ->
          let resp =
            serve ~assets
              ~on_submit:(fun _ -> Error "boom")
              (request_text "POST" "/run" (run_headers valid_form) valid_form)
          in
          assert_bool "400" (starts_with resp "HTTP/1.1 400");
          assert_bool "message" (contains resp "boom")) );
  ]

let tests =
  "gui test suite"
  >::: [
         "Gui_to_backend.of_fields" >::: of_fields_tests;
         "Gui_server.decode_form" >::: decode_tests;
         "Gui_server.handle" >::: server_tests;
       ]

let _ = run_test_tt_main tests
