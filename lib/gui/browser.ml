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

(** Split [text] at the first "\n---\n" into the parts before and after it;
    the second part is empty if there is no separator. *)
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

(** Whether the chart shows its linear y-axis instead of the default log one.
    Kept across runs, so a new chart opens on the scale last chosen. *)
let linear_scale = ref false

let button id =
  Option.get (Dom_html.getElementById_coerce id Dom_html.CoerceTo.button)

(** The Scale control's two segments, [Linear | Log]. *)
let scale_buttons () = [ (button "scale-linear", true); (button "scale-log", false) ]

(** Show the chosen scale: the chart switches when its <svg> has the class
    "pbpk-linear" (Plot.linear_class; the browser cannot link the backend
    library, so the name is repeated here). The chosen segment is marked
    [aria-pressed="true"], which the stylesheet shows as filled. *)
let apply_scale () =
  (match
     Js.Opt.to_option
       ((element "result-plot")##querySelector (Js.string "svg"))
   with
  | Some svg ->
      if !linear_scale then svg##.classList##add (Js.string "pbpk-linear")
      else svg##.classList##remove (Js.string "pbpk-linear")
  | None -> ());
  List.iter
    (fun (b, linear) ->
      b##setAttribute (Js.string "aria-pressed")
        (Js.string (string_of_bool (linear = !linear_scale))))
    (scale_buttons ())

(** Show the chart [svg] above the results table, on the chosen scale. The
    backend's {!Plot} builds it and escapes compartment names, so it is safe
    to insert as markup. *)
let show_plot svg =
  (element "result-plot")##.innerHTML := Js.string svg;
  apply_scale ();
  List.iter (fun (b, _) -> b##.disabled := Js._false) (scale_buttons ())

let initial_table_rows = 5
let table_page_size = 50
let table_rows = ref []
let rendered_table_rows = ref 0

(** [append_table_rows count] appends up to [count] more prepared result rows to
    the table, then updates the expansion button for the remaining rows. *)
let append_table_rows count =
  let doc = Dom_html.document in
  let body = element "result-body" in
  let start = !rendered_table_rows in
  let stop = min (List.length !table_rows) (start + count) in
  List.iteri
    (fun i cells ->
      if i >= start && i < stop then (
        let row = Dom_html.createTr doc in
        List.iter
          (fun text ->
            let cell = Dom_html.createTd doc in
            cell##.textContent := Js.some (Js.string text);
            Dom.appendChild row cell)
          cells;
        Dom.appendChild body row))
    !table_rows;
  rendered_table_rows := stop;
  let more = button "table-more" in
  if stop < List.length !table_rows then (
    let remaining = List.length !table_rows - stop in
    more##.textContent :=
      Js.some
        (Js.string
           (Printf.sprintf "View %d more rows" (min table_page_size remaining)));
    more##removeAttribute (Js.string "hidden"))
  else if List.length !table_rows > initial_table_rows then (
    more##.textContent := Js.some (Js.string "Show first 5 rows");
    more##removeAttribute (Js.string "hidden"))
  else more##setAttribute (Js.string "hidden") (Js.string "")

(** Fill the results table with the time and concentration (mg/L) columns of
    [csv], initially showing the first five time points. More rows are appended
    in batches when the user expands the table. *)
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
      let tr cells =
        let row = Dom_html.createTr doc in
        List.iter
          (fun text ->
            let cell = Dom_html.createTh doc in
            cell##.textContent := Js.some (Js.string text);
            Dom.appendChild row cell)
          cells;
        row
      in
      let head = element "result-head" and body = element "result-body" in
      head##.innerHTML := Js.string "";
      body##.innerHTML := Js.string "";
      Dom.appendChild head (tr (pick header));
      let n = List.length data in
      table_rows := List.map pick data;
      rendered_table_rows := 0;
      append_table_rows initial_table_rows;
      set_text "result-note"
        (Printf.sprintf "%d time points. The full time series is saved to data/time_series_data.csv." n)

let main () =
  let* _ = Lwt_js_events.onload () in
  let run =
    Option.get (Dom_html.getElementById_coerce "run" Dom_html.CoerceTo.button)
  in
  run##.disabled := Js._false;
  List.iter
    (fun (b, linear) ->
      Lwt.async (fun () ->
          Lwt_js_events.clicks b (fun _ _ ->
              linear_scale := linear;
              apply_scale ();
              Lwt.return_unit)))
    (scale_buttons ());
  let more = button "table-more" in
  Lwt.async (fun () ->
      Lwt_js_events.clicks more (fun _ _ ->
          if !rendered_table_rows >= List.length !table_rows then (
            (element "result-body")##.innerHTML := Js.string "";
            rendered_table_rows := 0;
            append_table_rows initial_table_rows)
          else append_table_rows table_page_size;
          Lwt.return_unit));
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
            let summary, rest = split_reply response.content in
            let csv, svg = split_reply rest in
            set_text "status" "Simulation finished.";
            set_text "submitted-config" summary;
            show_plot svg;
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
