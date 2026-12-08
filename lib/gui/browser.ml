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
      "patient-age";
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

(** Whether the chart shows only its first 2 hours instead of the full run.
    Kept across runs while they last longer than 2 hours. *)
let early_range = ref false

(** [button id] is the button element with id [id]. Requires that it
    exists. *)
let button id =
  Option.get (Dom_html.getElementById_coerce id Dom_html.CoerceTo.button)

(** The Scale control's two segments, [Linear | Log]. *)
let scale_buttons () =
  [ (button "scale-linear", true); (button "scale-log", false) ]

(** The Time range control's two segments, [Full | Hours 0-2]. *)
let range_buttons () =
  [ (button "range-full", false); (button "range-early", true) ]

(** The chart's <svg>, if a run has drawn one. *)
let plot_svg () =
  Js.Opt.to_option ((element "result-plot")##querySelector (Js.string "svg"))

(** Whether the chart has a first-2-hours view: only runs longer than 2 hours
    do (Plot.early_class). *)
let has_early_view () =
  match plot_svg () with
  | Some svg ->
      Js.Opt.test (svg##querySelector (Js.string ".pbpk-range-early"))
  | None -> false

(** Show the chosen scale and time range. The chart switches when its <svg>
    has the class "pbpk-linear" (Plot.linear_class) or "pbpk-early"
    (Plot.early_class); the browser cannot link the backend library, so the
    names are repeated here. The chosen segments are marked
    [aria-pressed="true"], which the stylesheet shows as filled. *)
let apply_view () =
  let toggle svg cls on =
    if on then svg##.classList##add (Js.string cls)
    else svg##.classList##remove (Js.string cls)
  in
  (match plot_svg () with
  | Some svg ->
      toggle svg "pbpk-linear" !linear_scale;
      toggle svg "pbpk-early" !early_range
  | None -> ());
  let mark buttons chosen =
    List.iter
      (fun (b, v) ->
        b##setAttribute (Js.string "aria-pressed")
          (Js.string (string_of_bool (v = chosen))))
      buttons
  in
  mark (scale_buttons ()) !linear_scale;
  mark (range_buttons ()) !early_range

(** Show the chart [svg] above the results table, on the chosen scale and
    time range. The backend's {!Plot} builds it and escapes compartment
    names, so it is safe to insert as markup. A run of at most 2 hours has
    no first-hours view, so its Hours 0-2 segment is disabled and the full
    run is shown. *)
let show_plot svg =
  (element "result-plot")##.innerHTML := Js.string svg;
  let early_ok = has_early_view () in
  if not early_ok then early_range := false;
  List.iter (fun (b, _) -> b##.disabled := Js._false) (scale_buttons ());
  (button "range-full")##.disabled := Js._false;
  (button "range-early")##.disabled := Js.bool (not early_ok);
  apply_view ()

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

(** [with_commas n] is [n] with thousands separators, e.g. ["12,001"]. *)
let with_commas n =
  let s = string_of_int n in
  let len = String.length s in
  String.concat ""
    (List.init len (fun i ->
         let c = String.make 1 s.[i] in
         if i > 0 && (len - i) mod 3 = 0 then "," ^ c else c))

(** [compartment_label h] is the display name of CSV column [h]
    (["remaining_tissues_mg_per_l"] gives ["Remaining Tissues"]), or [None] if
    [h] is not a concentration column. *)
let compartment_label h =
  let suffix = "_mg_per_l" in
  if not (String.ends_with ~suffix h) then None
  else
    String.sub h 0 (String.length h - String.length suffix)
    |> String.split_on_char '_'
    |> List.filter (( <> ) "")
    |> List.map String.capitalize_ascii
    |> String.concat " " |> Option.some

(** [set_visible id v] shows or hides element [id]. *)
let set_visible id v =
  let e = element id in
  if v then e##removeAttribute (Js.string "hidden")
  else e##setAttribute (Js.string "hidden") (Js.string "")

(** Fill the results description and table from [csv]: the description names
    the compartments and counts the time points, and the table shows the time
    and concentration (mg/L) columns, initially the first five time points.
    More rows are appended in batches when the user expands the table. *)
let show_results csv =
  let doc = Dom_html.document in
  let rows =
    String.split_on_char '\n' csv
    |> List.filter (fun l -> l <> "")
    |> List.map (String.split_on_char ',')
  in
  match rows with
  | [] ->
      set_text "result-note" "No simulation results yet.";
      set_visible "result-points" false;
      set_visible "result-file" false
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
        ("Concentration vs. Time for "
        ^ String.concat ", " (List.filter_map compartment_label header));
      set_text "result-points" ("Total Time Points: " ^ with_commas n);
      set_visible "result-points" true;
      set_visible "result-file" true

(** Show [text] in the status line, styled as an error when [error]. *)
let set_status ?(error = false) text =
  set_text "status" text;
  let status = element "status" in
  if error then status##.classList##add (Js.string "error")
  else status##.classList##remove (Js.string "error")

(** Make each example drug's Try This button (any button with a
    [data-smiles] attribute) also say which drug was loaded and move focus to
    the SMILES field, so the user sees the form. The button's inline handler
    already fills in the SMILES before the script loads. *)
let wire_examples () =
  let buttons =
    Dom_html.document##querySelectorAll (Js.string "button[data-smiles]")
  in
  for i = 0 to buttons##.length - 1 do
    Js.Opt.iter (buttons##item i) (fun b ->
        Lwt.async (fun () ->
            Lwt_js_events.clicks b (fun _ _ ->
                Js.Opt.iter (b##getAttribute (Js.string "data-smiles"))
                  (fun smiles -> (input "drug-smiles")##.value := smiles);
                let name =
                  Js.Opt.case
                    (Js.Opt.bind b##.parentNode (fun card ->
                         Js.Opt.bind (Dom_html.CoerceTo.element card)
                           (fun card ->
                             card##querySelector (Js.string "h3"))))
                    (fun () -> "The example drug")
                    (fun h ->
                      Js.Opt.case h##.textContent
                        (fun () -> "The example drug")
                        Js.to_string)
                in
                set_status
                  (name
                 ^ " is in the Drug SMILES field. Check the patient fields, \
                    then click Run.");
                (input "drug-smiles")##focus;
                Lwt.return_unit)))
  done

let main () =
  let* _ = Lwt_js_events.onload () in
  wire_examples ();
  let run =
    Option.get (Dom_html.getElementById_coerce "run" Dom_html.CoerceTo.button)
  in
  run##.disabled := Js._false;
  let on_clicks buttons choice =
    List.iter
      (fun (b, v) ->
        Lwt.async (fun () ->
            Lwt_js_events.clicks b (fun _ _ ->
                choice := v;
                apply_view ();
                Lwt.return_unit)))
      buttons
  in
  on_clicks (scale_buttons ()) linear_scale;
  on_clicks (range_buttons ()) early_range;
  let more = button "table-more" in
  Lwt.async (fun () ->
      Lwt_js_events.clicks more (fun _ _ ->
          if !rendered_table_rows >= List.length !table_rows then (
            (element "result-body")##.innerHTML := Js.string "";
            rendered_table_rows := 0;
            append_table_rows initial_table_rows)
          else append_table_rows table_page_size;
          Lwt.return_unit));
  set_status
    "Ready. Pick an example drug or paste a SMILES, check the patient \
     fields, then click Run.";
  let rec wait_for_run () =
    let* _ = Lwt_js_events.click run in
    run##.disabled := Js._true;
    set_status "Running the simulation… (calculating logP can take a few seconds)";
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
            set_status
              "Simulation finished. The calculated logP and clearances are \
               under Submitted configuration.";
            set_text "submitted-config" summary;
            show_plot svg;
            show_results csv)
          else if response.code = 0 then
            set_status ~error:true
              "Cannot reach the app. Check that it is still running in \
               Terminal."
          else
            set_status ~error:true
              ("Could not run the simulation: " ^ response.content);
          Lwt.return_unit)
        (fun _ ->
          set_status ~error:true
            "Cannot reach the app. Check that it is still running in Terminal.";
          Lwt.return_unit)
    in
    run##.disabled := Js._false;
    wait_for_run ()
  in
  wait_for_run ()

let () = Lwt.async main
