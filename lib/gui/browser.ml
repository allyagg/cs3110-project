open Js_of_ocaml
(** Browser-only code: wait for Run, read the current fields, and submit them.
*)

open Js_of_ocaml_lwt
open Lwt.Syntax

let element = Dom_html.getElementById
let set_text id text = (element id)##.textContent := Js.some (Js.string text)

let input id =
  match Dom_html.getElementById_coerce id Dom_html.CoerceTo.input with
  | Some input -> input
  | None -> failwith ("Missing input: " ^ id)

let read_user_input () =
  List.map
    (fun id -> (id, `String (input id)##.value))
    [
      "dose";
      "drug-smiles";
      "duration";
      "step";
      "patient-heart-rate";
      "patient-height";
      "patient-weight";
      "patient-sex";
      "hepatic-clearance";
      "renal-clearance";
    ]

(** Split the server's reply into the config summary and the results CSV. *)
let split_reply text =
  let sep = "\n---\n" in
  let n = String.length text and k = String.length sep in
  let rec find i =
    if i + k > n then (text, "")
    else if String.sub text i k = sep then
      (String.sub text 0 i, String.sub text (i + k) (n - i - k))
    else find (i + 1)
  in
  find 0

let max_table_rows = 200

(** Fill the results table with the time and concentration (mg/L) columns of
    [csv], showing at most [max_table_rows] evenly spaced rows plus the last. *)
let show_results csv =
  let doc = Dom_html.document in
  let rows =
    String.split_on_char '\n' csv
    |> List.filter (fun l -> l <> "")
    |> List.map (String.split_on_char ',')
  in
  match rows with
  | [] -> set_text "result-note" "No simulation results yet."
  | header :: data ->
      let keep =
        List.mapi (fun i h -> (i, h)) header
        |> List.filter (fun (_, h) ->
               h = "time"
               || String.ends_with ~suffix:"_mg_per_l" h)
        |> List.map fst
      in
      let pick row = List.filteri (fun i _ -> List.mem i keep) row in
      let tr tag cells =
        let row = Dom_html.createTr doc in
        List.iter
          (fun text ->
            let cell =
              if tag = "th" then Dom_html.createTh doc
              else Dom_html.createTd doc
            in
            cell##.textContent := Js.some (Js.string text);
            Dom.appendChild row cell)
          cells;
        row
      in
      let head = element "result-head" and body = element "result-body" in
      head##.innerHTML := Js.string "";
      body##.innerHTML := Js.string "";
      Dom.appendChild head (tr "th" (pick header));
      let n = List.length data in
      let every = max 1 (n / max_table_rows) in
      List.iteri
        (fun i row ->
          if i mod every = 0 || i = n - 1 then
            Dom.appendChild body (tr "td" (pick row)))
        data;
      set_text "result-note"
        (Printf.sprintf
           "%d time points%s. The full CSV is in data/time_series_data.csv."
           n
           (if every = 1 then ""
            else Printf.sprintf " (table shows 1 row in %d)" every))

let main () =
  let* _ = Lwt_js_events.onload () in
  let run =
    Option.get (Dom_html.getElementById_coerce "run" Dom_html.CoerceTo.button)
  in
  run##.disabled := Js._false;
  set_text "status" "Ready. Fill in the fields, then click Run.";
  let rec wait_for_run () =
    let* _ = Lwt_js_events.click run in
    run##.disabled := Js._true;
    set_text "status" "Running the simulation…";
    set_text "submitted-config" "";
    let* () =
      Lwt.catch
        (fun () ->
          let* response =
            XmlHttpRequest.perform_raw_url
              ~headers:[ ("X-PBPK-Run", "1") ]
              ~contents:(`POST_form (read_user_input ()))
              "/run"
          in
          if response.code = 200 then (
            let summary, csv = split_reply response.content in
            set_text "status" "Simulation finished.";
            set_text "submitted-config" summary;
            show_results csv)
          else if response.code = 0 then
            set_text "status"
              "Cannot reach the app. Check that it is still running in \
               Terminal."
          else set_text "status" response.content;
          Lwt.return_unit)
        (fun _ ->
          set_text "status"
            "Cannot reach the app. Check that it is still running in Terminal.";
          Lwt.return_unit)
    in
    run##.disabled := Js._false;
    wait_for_run ()
  in
  wait_for_run ()

let () = Lwt.async main
