(* Tests Plot: SVG structure, axis scaling and ticks, log/linear and time-range
   views, downsampling, escaping, and file output. *)
open OUnit2
open Cs3110_project

(** [raises_invalid f] checks that [f ()] raises [Invalid_argument]. *)
let raises_invalid f =
  match f () with
  | _ -> assert_failure "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

(** [series ()] is a two-compartment series. Blood (5 L) goes 100 -> 60 mg and
    liver (2 L) 0 -> 30 mg over one hour, so concentrations are blood 20 -> 12
    mg/L and liver 0 -> 15 mg/L. *)
let series () =
  let s0 =
    State.create ~names:[ "blood"; "liver" ] ~volumes:[ 5.; 2. ] [ 100.; 0. ]
  in
  Data.of_states [ s0; State.update ~time:1. ~eliminated:10. [| 60.; 30. |] s0 ]

(** [find_from s sub i] is [Some j] for the first index [j >= i] where [sub]
    occurs in [s], or [None] if there is none. *)
let rec find_from s sub i =
  if i + String.length sub > String.length s then None
  else if String.sub s i (String.length sub) = sub then Some i
  else find_from s sub (i + 1)

(** [contains s sub] is whether [sub] occurs in [s]. *)
let contains s sub = find_from s sub 0 <> None

(** [count s sub] is the number of (possibly overlapping) occurrences of [sub]
    in [s]. *)
let count s sub =
  let rec go i acc =
    match find_from s sub i with
    | None -> acc
    | Some j -> go (j + 1) (acc + 1)
  in
  go 0 0

(** [assert_contains svg sub] checks that [sub] occurs in [svg]. *)
let assert_contains svg sub = assert_bool ("missing: " ^ sub) (contains svg sub)

let plot_tests =
  [
    (* A complete SVG document a browser can display on its own. *)
    ( "to_svg is a standalone svg document" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      assert_bool "starts with <svg" (String.starts_with ~prefix:"<svg" svg);
      assert_bool "ends with </svg>" (String.ends_with ~suffix:"</svg>\n" svg);
      assert_contains svg "xmlns=\"http://www.w3.org/2000/svg\"" );
    (* One line and one legend entry per compartment. *)
    ( "one line per compartment" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      (* Two scales, each with a line per compartment. *)
      assert_equal ~printer:string_of_int 4 (count svg "<polyline");
      assert_contains svg ">blood</text>";
      assert_contains svg ">liver</text>" );
    (* Hand-placed points. Time runs 0-1 h over x = 56..490; concentration is on
       a log axis of 10-100 mg/L over y = 316..16, so c sits at 316 - 300 *
       (log10 c - 1). Blood: 20 -> 12 mg/L; liver: 0 -> 15 mg/L, and its zero at
       t = 0 is left off the log axis. Compartment 0 (blood) gets the first
       color, compartment 1 the second. *)
    ( "points are scaled to the axes, in compartment order" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      let blood =
        "stroke=\"#9b1b30\" stroke-width=\"2\" stroke-linejoin=\"round\" \
         stroke-linecap=\"round\" points=\"56.00,225.69 490.00,292.25\""
      in
      let liver =
        "stroke=\"#e8711a\" stroke-width=\"2\" stroke-linejoin=\"round\" \
         stroke-linecap=\"round\" points=\"490.00,263.17\""
      in
      assert_contains svg blood;
      assert_contains svg liver;
      assert_bool "blood before liver"
        (Option.get (find_from svg blood 0) < Option.get (find_from svg liver 0))
    );
    (* The linear layer starts at zero, so it keeps liver's zero at t = 0. Axis:
       0-20 mg/L over y = 316..16. *)
    ( "linear layer is scaled from zero" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      let lin =
        match find_from svg "<g class=\"pbpk-scale-linear\">" 0 with
        | Some i -> String.sub svg i (String.length svg - i)
        | None -> assert_failure "no linear layer"
      in
      assert_contains lin "points=\"56.00,16.00 490.00,136.00\"";
      assert_contains lin "points=\"56.00,316.00 490.00,91.00\"";
      assert_contains lin ">Concentration (mg/L)</text>";
      List.iter
        (fun v -> assert_contains lin (">" ^ v ^ "</text>"))
        [ "0"; "5"; "10"; "15"; "20" ] );
    (* Log is the default; the linear class switches layers, and every rule is
       scoped to the chart. *)
    ( "scale toggle is the linear class on the chart" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      assert_equal "pbpk-linear" Plot.linear_class;
      assert_contains svg "class=\"pbpk-plot\"";
      assert_contains svg ".pbpk-plot .pbpk-scale-linear{display:none}";
      assert_contains svg
        ".pbpk-plot.pbpk-linear .pbpk-scale-linear{display:inline}";
      assert_contains svg ".pbpk-plot.pbpk-linear .pbpk-scale-log{display:none}";
      let log_at = Option.get (find_from svg "pbpk-scale-log\">" 0) in
      let lin_at = Option.get (find_from svg "pbpk-scale-linear\">" 0) in
      assert_bool "log layer first" (log_at < lin_at) );
    (* Axis titles carry units; time ticks are round values and concentration
       ticks are powers of ten spanning the data. *)
    ( "axes are labeled with units and round ticks" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      assert_contains svg ">Time (hours)</text>";
      assert_contains svg ">Concentration (mg/L, log)</text>";
      List.iter
        (fun v -> assert_contains svg (">" ^ v ^ "</text>"))
        [ "10"; "100"; "0"; "0.2"; "0.4"; "1" ];
      let log_layer =
        let i = Option.get (find_from svg "pbpk-scale-log" 0) in
        let j = Option.get (find_from svg "pbpk-scale-linear\">" i) in
        String.sub svg i (j - i)
      in
      assert_bool "no linear tick 5 on the log scale"
        (not (contains log_layer ">5</text>")) );
    (* Fast decay would need many decades; the axis keeps at most four below the
       top, and points under it are left out. *)
    ( "log axis spans at most four decades" >:: fun _ ->
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 100. ] in
      let s1 = State.update ~time:1. ~eliminated:0. [| 1e-8 |] s0 in
      let svg = Plot.to_svg (Data.of_states [ s0; s1 ]) in
      assert_contains svg ">0.01</text>";
      assert_bool "no tick below 0.01" (not (contains svg ">0.001</text>"));
      assert_contains svg "points=\"56.00,16.00\"" );
    (* Legend text is readable: underscores become spaces. *)
    ( "underscores in names are shown as spaces" >:: fun _ ->
      let s0 =
        State.create ~names:[ "remaining_tissue" ] ~volumes:[ 1. ] [ 1. ]
      in
      let svg = Plot.to_svg (Data.of_states [ s0 ]) in
      assert_contains svg ">remaining tissue</text>";
      assert_bool "no underscore" (not (contains svg "remaining_tissue")) );
    (* Hovering a line names its compartment's peak. *)
    ( "each line has a peak tooltip" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      assert_contains svg "<title>blood: peak 20 mg/L at 0 h</title>";
      assert_contains svg "<title>liver: peak 15 mg/L at 1 h</title>" );
    (* A single time point and an all-zero series still give finite axes. *)
    ( "degenerate series do not divide by zero" >:: fun _ ->
      let zero = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 0. ] in
      let svg = Plot.to_svg (Data.of_states [ zero ]) in
      assert_bool "no nan" (not (contains svg "nan"));
      assert_bool "no inf" (not (contains svg "inf"));
      assert_equal ~printer:string_of_int 2 (count svg "<polyline") );
    (* Names are text, so markup characters must be escaped. *)
    ( "compartment names are escaped" >:: fun _ ->
      let s0 =
        State.create ~names:[ "a<b"; "c&d" ] ~volumes:[ 1.; 1. ] [ 1.; 1. ]
      in
      let svg = Plot.to_svg (Data.of_states [ s0 ]) in
      assert_contains svg ">a&lt;b</text>";
      assert_contains svg ">c&amp;d</text>";
      assert_bool "raw < not present" (not (contains svg "a<b")) );
    (* Colors are fixed per compartment, so there is a limit. *)
    ( "more compartments than colors is rejected" >:: fun _ ->
      let n = Plot.max_series + 1 in
      let s0 =
        State.create
          ~names:(List.init n string_of_int)
          ~volumes:(List.init n (fun _ -> 1.))
          (List.init n (fun _ -> 1.))
      in
      raises_invalid (fun () -> Plot.to_svg (Data.of_states [ s0 ])) );
    (* Long runs are downsampled for drawing; Data keeps every step. *)
    ( "long series are downsampled, keeping ends and peak" >:: fun _ ->
      (* 12,001 steps of 0.002 h (24 h). Liver peaks at step 7,000 (14 h), which
         no log- or evenly spaced sample time lands on exactly. *)
      let n = 12_001 in
      let s0 =
        State.create ~names:[ "blood"; "liver" ] ~volumes:[ 1.; 1. ]
          [ 100.; 1. ]
      in
      let states =
        List.init n (fun i ->
            if i = 0 then s0
            else
              let t = float_of_int i *. 0.002 in
              State.update ~time:t ~eliminated:0.
                [| 100. *. exp (-.t); (if i = 7_000 then 50. else 1.) |]
                s0)
      in
      let d = Data.of_states states in
      let svg = Plot.to_svg d in
      let polylines =
        String.split_on_char '<' svg
        |> List.filter (String.starts_with ~prefix:"polyline")
      in
      (* Full range first: log layer (blood, liver), then linear; then the same
         four for the first 2 h, since the run is longer. *)
      assert_equal ~printer:string_of_int 8 (List.length polylines);
      List.iter
        (fun p ->
          let pts = count p "," in
          assert_bool
            (Printf.sprintf "%d points drawn" pts)
            (pts > 100 && pts <= Plot.max_points + 2))
        polylines;
      (* First and last steps: the axis runs 0-24 h (a tick every 2 h), so x =
         56 at 0 h and x = 490 at 24 h (checked on liver: blood has decayed
         below the log axis by then). *)
      assert_contains (List.hd polylines) "points=\"56.00,";
      assert_contains (List.nth polylines 1) " 490.00,";
      (* Liver's peak at 14 h: x = 56 + 434 * 14 / 24. *)
      assert_contains (List.nth polylines 1) "309.17,";
      assert_contains svg "<title>liver: peak 50 mg/L at 14 h</title>";
      assert_equal ~printer:string_of_int n (Data.length d) );
    (* Runs longer than 2 h get a second, first-2-hours view, shown by the early
       class; every rule is scoped to the chart. *)
    ( "long runs have a first-hours view" >:: fun _ ->
      assert_equal "pbpk-early" Plot.early_class;
      assert_equal 2. Plot.early_hours;
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 100. ] in
      let states =
        List.init 13 (fun i ->
            if i = 0 then s0
            else
              State.update
                ~time:(float_of_int i *. 0.5)
                ~eliminated:0.
                [| 100. *. exp (-.float_of_int i) |]
                s0)
      in
      let svg = Plot.to_svg (Data.of_states states) in
      assert_contains svg ".pbpk-plot .pbpk-range-early{display:none}";
      assert_contains svg
        ".pbpk-plot.pbpk-early .pbpk-range-early{display:inline}";
      assert_contains svg ".pbpk-plot.pbpk-early .pbpk-range-full{display:none}";
      let full_at =
        Option.get (find_from svg "<g class=\"pbpk-range-full\">" 0)
      in
      let early_at =
        match find_from svg "<g class=\"pbpk-range-early\">" 0 with
        | Some i -> i
        | None -> assert_failure "no early view"
      in
      assert_bool "full view first" (full_at < early_at);
      assert_equal ~printer:string_of_int 4 (count svg "<polyline") );
    (* The early view's time axis runs 0-2 h, and its steps are only those in
       the window: 0, 0.5, 1, 1.5, 2 h at x = 56 + 434 * t / 2. Its linear axis
       is fitted to the window's top value, 100 mg/L. *)
    ( "first-hours view is fitted to its window" >:: fun _ ->
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 100. ] in
      let states =
        List.init 13 (fun i ->
            if i = 0 then s0
            else
              State.update
                ~time:(float_of_int i *. 0.5)
                ~eliminated:0.
                [| 100. -. float_of_int (i * 5) |]
                s0)
      in
      let svg = Plot.to_svg (Data.of_states states) in
      let i = Option.get (find_from svg "<g class=\"pbpk-range-early\">" 0) in
      let early = String.sub svg i (String.length svg - i) in
      let lin =
        let j =
          Option.get (find_from early "<g class=\"pbpk-scale-linear\">" 0)
        in
        String.sub early j (String.length early - j)
      in
      assert_contains lin
        "points=\"56.00,16.00 164.50,31.00 273.00,46.00 381.50,61.00 \
         490.00,76.00\"";
      List.iter
        (fun v -> assert_contains early (">" ^ v ^ "</text>"))
        [ "0"; "0.5"; "1"; "1.5"; "2" ];
      assert_bool "no 6 h tick in the early view"
        (not (contains early ">6</text>")) );
    (* Runs of at most 2 h have only the full view. *)
    ( "short runs have no first-hours view" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      assert_contains svg "<g class=\"pbpk-range-full\">";
      assert_bool "no early view"
        (not (contains svg "<g class=\"pbpk-range-early\">"));
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 1. ] in
      let two_h =
        Data.of_states [ s0; State.update ~time:2. ~eliminated:0. [| 1. |] s0 ]
      in
      assert_bool "exactly 2 h has no early view"
        (not (contains (Plot.to_svg two_h) "<g class=\"pbpk-range-early\">")) );
    (* Time ticks adapt to the range shown: every 2 h over a 24 h run, and every
       0.25 h in its first-2-hours view. *)
    ( "time ticks adapt to the visible range" >:: fun _ ->
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 100. ] in
      let states =
        List.init 97 (fun i ->
            if i = 0 then s0
            else
              State.update
                ~time:(float_of_int i *. 0.25)
                ~eliminated:0.
                [| 100. *. exp (-.float_of_int i /. 10.) |]
                s0)
      in
      let svg = Plot.to_svg (Data.of_states states) in
      let x_labels part =
        String.split_on_char '<' part
        |> List.filter_map (fun el ->
            if
              String.starts_with ~prefix:"text" el
              && contains el "y=\"334.00\" text-anchor=\"middle\""
            then Some (List.nth (String.split_on_char '>' el) 1)
            else None)
      in
      let i = Option.get (find_from svg "<g class=\"pbpk-range-early\">" 0) in
      let full = String.sub svg 0 i
      and early = String.sub svg i (String.length svg - i) in
      assert_equal ~printer:(String.concat " ")
        [
          "0";
          "2";
          "4";
          "6";
          "8";
          "10";
          "12";
          "14";
          "16";
          "18";
          "20";
          "22";
          "24";
        ]
        (x_labels full);
      assert_equal ~printer:(String.concat " ")
        [ "0"; "0.25"; "0.5"; "0.75"; "1"; "1.25"; "1.5"; "1.75"; "2" ]
        (x_labels early) );
    (* Faint minor gridlines: 2-9 per decade on the log axis, halfway between
       ticks on the linear one. The series' log axis is 10-100 mg/L (one decade,
       so 8 minor lines at 20..90) and its linear axis 0-20 mg/L in steps of 5
       (4 minor lines at 2.5, 7.5, 12.5, 17.5). *)
    ( "minor gridlines are fainter, per decade or halfway" >:: fun _ ->
      let svg = Plot.to_svg (series ()) in
      let minor = "stroke=\"#f3f3f3\"" and major = "stroke=\"#e5e5e5\"" in
      let split =
        Option.get (find_from svg "<g class=\"pbpk-scale-linear\">" 0)
      in
      let log_layer = String.sub svg 0 split
      and lin_layer = String.sub svg split (String.length svg - split) in
      assert_equal ~printer:string_of_int 8 (count log_layer minor);
      assert_equal ~printer:string_of_int 2 (count log_layer major);
      assert_equal ~printer:string_of_int 4 (count lin_layer minor);
      assert_equal ~printer:string_of_int 5 (count lin_layer major);
      (* 20 mg/L on the log axis: y = 316 - 300 * log10 2. *)
      assert_contains log_layer
        "y1=\"225.69\" x2=\"490.00\" y2=\"225.69\" stroke=\"#f3f3f3\"";
      (* 2.5 mg/L on the linear axis: y = 316 - 300 * 2.5 / 20. *)
      assert_contains lin_layer
        "y1=\"278.50\" x2=\"490.00\" y2=\"278.50\" stroke=\"#f3f3f3\"" );
    (* Short series are drawn in full. *)
    ( "short series are not downsampled" >:: fun _ ->
      let s0 = State.create ~names:[ "x" ] ~volumes:[ 1. ] [ 10. ] in
      let states =
        List.init 50 (fun i ->
            State.update ~time:(float_of_int i) ~eliminated:0.
              [| 10. +. float_of_int i |]
              s0)
      in
      let svg = Plot.to_svg (Data.of_states states) in
      let line =
        List.find
          (String.starts_with ~prefix:"polyline")
          (String.split_on_char '<' svg)
      in
      assert_equal ~printer:string_of_int 50 (count line ",") );
    (* Write to a temporary file and read it back. *)
    ( "save_svg writes to_svg to a file" >:: fun _ ->
      let path = Filename.temp_file "plot" ".svg" in
      Plot.save_svg path (series ());
      let ic = open_in path in
      let contents = really_input_string ic (in_channel_length ic) in
      close_in ic;
      Sys.remove path;
      assert_equal ~printer:(fun s -> s) (Plot.to_svg (series ())) contents );
  ]

let _ = run_test_tt_main ("Plot" >::: plot_tests)
