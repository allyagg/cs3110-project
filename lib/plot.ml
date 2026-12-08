(* Chart geometry in SVG user units. The plot area is the rectangle left of the
   legend and above the x-axis labels. *)
let width = 640.
let height = 360.
let margin_left = 56.
let margin_right = 150.
let margin_top = 16.
let margin_bottom = 44.
let plot_w = width -. margin_left -. margin_right
let plot_h = height -. margin_top -. margin_bottom

(* Colors: compartment [i] always gets [series_colors.(i)], so an organ keeps
   its color across runs. Text uses the text inks, never a series color. *)
let series_colors =
  [|
    "#9b1b30" (* blood: dark red *);
    "#e8711a" (* liver: orange *);
    "#e0b000" (* kidneys: golden yellow, dark enough to read on white *);
    "#1f3a68" (* remaining tissues: navy *);
    "#ee7fac";
    "#008a17";
    "#6a4ce2";
    "#00b894";
  |]

let max_series = Array.length series_colors
let surface = "#ffffff"
let grid = "#e5e5e5"

(* Minor gridlines: fainter than [grid], so the data lines stay dominant. *)
let minor_grid = "#f3f3f3"
let text_primary = "#191919"
let text_secondary = "#666666"

(** [escape s] is [s] with the XML markup characters &, <, > and the double
    quote replaced by entity references, so it can be placed in SVG text. *)
let escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(** [ticks lo hi] is about five evenly spaced round values (steps of 1, 2 or 5
    times a power of ten) whose first is <= [lo] and last is >= [hi]. If
    [hi <= lo], the range is taken to be [lo] to [lo +. 1.]. *)
let ticks lo hi =
  let hi = if hi <= lo then lo +. 1. else hi in
  let raw = (hi -. lo) /. 5. in
  let mag = 10. ** Float.round (floor (log10 raw)) in
  let r = raw /. mag in
  let step =
    mag
    *.
    if r <= 1. then 1. else if r <= 2. then 2. else if r <= 5. then 5. else 10.
  in
  (* The small slack keeps rounding error from adding an extra empty step. *)
  let first = floor ((lo /. step) +. 1e-9)
  and last = ceil ((hi /. step) -. 1e-9) in
  List.init
    (int_of_float (last -. first) + 1)
    (fun i -> (first +. float_of_int i) *. step)

(* Time-axis steps (h), from fine to coarse. [time_ticks] picks the finest that
   gives at most [max_time_intervals] intervals, so the 2 h view gets a tick
   every 0.25 h and a 24 h run one every 2 h. *)
let time_steps = [ 0.01; 0.02; 0.05; 0.1; 0.25; 0.5; 1.; 2.; 3.; 6.; 12.; 24. ]
let max_time_intervals = 12.

(** [time_ticks lo hi] is evenly spaced time ticks (h) from the multiple of the
    chosen step at or below [lo] to the one at or above [hi], where the step is
    the finest in [time_steps] giving at most [max_time_intervals] intervals.
    Runs too long for every step fall back to {!ticks}. *)
let time_ticks lo hi =
  let hi = if hi <= lo then lo +. 1. else hi in
  match
    List.find_opt
      (fun step -> (hi -. lo) /. step <= max_time_intervals +. 1e-9)
      time_steps
  with
  | None -> ticks lo hi
  | Some step ->
      let first = floor ((lo /. step) +. 1e-9)
      and last = ceil ((hi /. step) -. 1e-9) in
      List.init
        (int_of_float (last -. first) + 1)
        (fun i -> (first +. float_of_int i) *. step)

(* The most decades the log axis spans below its top tick. *)
let max_decades = 4

(** [log_ticks lo hi] is the powers of ten from the one at or below [lo] to the
    one at or above [hi], spanning at least one decade and at most
    [max_decades]. Requires [0 < lo <= hi]. *)
let log_ticks lo hi =
  let top = ceil (log10 hi -. 1e-9) in
  let bottom = floor (log10 lo +. 1e-9) in
  let bottom = Float.max bottom (top -. float_of_int max_decades) in
  let bottom = if bottom >= top then top -. 1. else bottom in
  List.init
    (int_of_float (top -. bottom) + 1)
    (fun i -> 10. ** (bottom +. float_of_int i))

(** [log_minor yt] is the minor gridline values for log-axis ticks [yt]: 2-9
    times each power of ten in [yt] except the last one. *)
let log_minor yt =
  List.concat_map
    (fun p -> List.init 8 (fun k -> p *. float_of_int (k + 2)))
    (List.filteri (fun i _ -> i < List.length yt - 1) yt)

(** [linear_minor yt] is the minor gridline values for linear-axis ticks [yt]:
    the value halfway between each pair of consecutive ticks. *)
let rec linear_minor = function
  | a :: (b :: _ as rest) -> ((a +. b) /. 2.) :: linear_minor rest
  | _ -> []

(** [display_name n] is compartment name [n] with underscores shown as spaces,
    for legend and tooltip text: ["remaining_tissue"] gives
    ["remaining tissue"]. *)
let display_name n = String.map (fun c -> if c = '_' then ' ' else c) n

(* Downsampling. A run at the default step has ~12,000 points per line; drawing
   them all makes a large, slow SVG. Lines are drawn through at most about
   [max_points] of them. Log-spaced times sample the fast early distribution
   phase densely; evenly spaced times keep the long tail smooth. *)
let log_samples = 200
let even_samples = 100
let max_points = log_samples + even_samples

(** [nearest ta t] is the index of the time in [ta] closest to [t]. Requires
    [ta] to be non-empty and sorted in increasing order. *)
let nearest ta t =
  let rec go lo hi =
    (* Invariant: ta.(lo) <= t <= ta.(hi), or lo = hi. *)
    if hi - lo <= 1 then if t -. ta.(lo) <= ta.(hi) -. t then lo else hi
    else
      let mid = (lo + hi) / 2 in
      if ta.(mid) <= t then go mid hi else go lo mid
  in
  let n = Array.length ta in
  if t <= ta.(0) then 0 else if t >= ta.(n - 1) then n - 1 else go 0 (n - 1)

(** [sample_indices ta columns] is the sorted, distinct indices of the points to
    draw from times [ta] and concentration arrays [columns] (one per
    compartment, each as long as [ta]): all of them if there are at most
    [max_points], otherwise the first, the last, each column's peak (first
    maximum), and the steps nearest the log-spaced and evenly spaced sample
    times. Requires [ta] to be non-empty and sorted. *)
let sample_indices ta columns =
  let n = Array.length ta in
  if n <= max_points then List.init n Fun.id
  else
    let t0 = ta.(0) and span = ta.(n - 1) -. ta.(0) in
    (* The first step after t0 sets where the log spacing starts. *)
    let first_dt =
      match Array.find_opt (fun t -> t > t0) ta with
      | Some t -> t -. t0
      | None -> span
    in
    let log_idx =
      List.init log_samples (fun k ->
          let f = float_of_int k /. float_of_int (log_samples - 1) in
          nearest ta (t0 +. (first_dt *. ((span /. first_dt) ** f))))
    in
    let even_idx =
      List.init even_samples (fun k ->
          nearest ta
            (t0 +. (span *. float_of_int k /. float_of_int (even_samples - 1))))
    in
    let peak_idx =
      List.map
        (fun cs ->
          let best = ref 0 in
          Array.iteri (fun i c -> if c > cs.(!best) then best := i) cs;
          !best)
        columns
    in
    List.sort_uniq compare ((0 :: (n - 1) :: log_idx) @ even_idx @ peak_idx)

(* The page switches scales by adding [linear_class] to the <svg>, and time
   ranges by adding [early_class]; these rules then show the matching layer.
   Every selector starts with the chart's own class so it cannot style the rest
   of the page. *)
let linear_class = "pbpk-linear"
let early_class = "pbpk-early"
let early_hours = 2.

let style =
  ".pbpk-plot .pbpk-scale-linear{display:none}.pbpk-plot.pbpk-linear \
   .pbpk-scale-linear{display:inline}.pbpk-plot.pbpk-linear \
   .pbpk-scale-log{display:none}.pbpk-plot \
   .pbpk-range-early{display:none}.pbpk-plot.pbpk-early \
   .pbpk-range-early{display:inline}.pbpk-plot.pbpk-early \
   .pbpk-range-full{display:none}"

(** [to_svg s] is an SVG line chart of every compartment's concentration in [s].
    Hovering a line shows its compartment's peak. Raises [Invalid_argument] if
    [s] has more than {!max_series} compartments. *)
let to_svg s =
  let names = State.names (Data.final s) in
  if List.length names > max_series then
    invalid_arg
      (Printf.sprintf "Plot.to_svg: at most %d compartments" max_series);
  let all_times = Array.of_list (Data.times s) in
  let all_columns =
    List.map (fun n -> Array.of_list (Data.concentrations_of n s)) names
  in
  let last xs = List.nth xs (List.length xs - 1) in
  let to_y frac = margin_top +. plot_h -. (frac *. plot_h) in
  let b = Buffer.create 16384 in
  let add fmt = Printf.bprintf b fmt in
  (* [panel cls n] draws, in a group of class [cls], the first [n] time steps on
     both y scales, with x and y axes fitted to those steps. *)
  let panel cls n =
    let ta = Array.sub all_times 0 n in
    let columns = List.map (fun ca -> Array.sub ca 0 n) all_columns in
    let xt = time_ticks ta.(0) ta.(n - 1) in
    let x0 = List.hd xt and x1 = last xt in
    let sx t = margin_left +. ((t -. x0) /. (x1 -. x0) *. plot_w) in
    let all = List.concat_map Array.to_list columns in
    (* Log axis: only positive concentrations can be placed on it. *)
    let log_yt =
      match List.filter (fun c -> c > 0.) all with
      | [] -> log_ticks 0.1 1.
      | c :: rest ->
          log_ticks
            (List.fold_left Float.min c rest)
            (List.fold_left Float.max c rest)
    in
    let lin_yt = ticks 0. (List.fold_left Float.max 0. all) in
    let log_sy =
      let l0 = log10 (List.hd log_yt) and l1 = log10 (last log_yt) in
      fun c -> to_y ((log10 c -. l0) /. (l1 -. l0))
    in
    let lin_sy =
      let y0 = List.hd lin_yt and y1 = last lin_yt in
      fun c -> to_y ((c -. y0) /. (y1 -. y0))
    in
    let drawn = sample_indices ta columns in
    (* [layer cls yt minor sy title keep] draws one y scale: a faint gridline at
       each [minor] value, a light gridline and label at each tick in [yt], the
       axis title, and a line per compartment through the drawn points whose
       concentration satisfies [keep]. Minor lines go first so the tick lines
       sit on top of them. *)
    let layer cls yt minor sy title keep =
      add "<g class=\"%s\">\n" cls;
      List.iter
        (fun v ->
          let y = sy v in
          add
            "<line x1=\"%.2f\" y1=\"%.2f\" x2=\"%.2f\" y2=\"%.2f\" \
             stroke=\"%s\" stroke-width=\"1\"/>\n"
            margin_left y (margin_left +. plot_w) y minor_grid)
        minor;
      List.iter
        (fun v ->
          let y = sy v in
          add
            "<line x1=\"%.2f\" y1=\"%.2f\" x2=\"%.2f\" y2=\"%.2f\" \
             stroke=\"%s\" stroke-width=\"1\"/>\n"
            margin_left y (margin_left +. plot_w) y grid;
          add
            "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"end\" \
             fill=\"%s\">%g</text>\n"
            (margin_left -. 8.) (y +. 4.) text_secondary v)
        yt;
      add
        "<text transform=\"translate(14 %.2f) rotate(-90)\" \
         text-anchor=\"middle\" fill=\"%s\">%s</text>\n"
        (margin_top +. (plot_h /. 2.))
        text_primary title;
      List.iteri
        (fun i (name, ca) ->
          let points =
            List.filter_map
              (fun k ->
                let c = ca.(k) in
                if keep c then
                  Some (Printf.sprintf "%.2f,%.2f" (sx ta.(k)) (sy c))
                else None)
              drawn
          in
          let tmax, cmax = Data.peak name s in
          add
            "<polyline fill=\"none\" stroke=\"%s\" stroke-width=\"2\" \
             stroke-linejoin=\"round\" stroke-linecap=\"round\" \
             points=\"%s\"><title>%s: peak %g mg/L at %g h</title></polyline>\n"
            series_colors.(i) (String.concat " " points)
            (escape (display_name name))
            cmax tmax)
        (List.combine names columns);
      add "</g>\n"
    in
    add "<g class=\"%s\">\n" cls;
    (* Log points below the axis (zero, or decayed past its bottom) are left
       out; the linear axis starts at zero, so it shows every point. *)
    let log_bottom = List.hd log_yt in
    layer "pbpk-scale-log" log_yt (log_minor log_yt) log_sy
      "Concentration (mg/L, log)" (fun c -> c >= log_bottom);
    layer "pbpk-scale-linear" lin_yt (linear_minor lin_yt) lin_sy
      "Concentration (mg/L)" (fun _ -> true);
    List.iter
      (fun v ->
        add
          "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"middle\" \
           fill=\"%s\">%g</text>\n"
          (sx v)
          (margin_top +. plot_h +. 18.)
          text_secondary v)
      xt;
    add "</g>\n"
  in
  add
    "<svg xmlns=\"http://www.w3.org/2000/svg\" class=\"pbpk-plot\" viewBox=\"0 \
     0 %g %g\" width=\"%g\" height=\"%g\" \
     style=\"width:100%%;height:auto;display:block\" role=\"img\" \
     aria-label=\"Concentration (mg/L) over time (hours) by compartment\" \
     font-family=\"system-ui, sans-serif\" font-size=\"12\">\n"
    width height width height;
  add "<style>%s</style>\n" style;
  add "<rect width=\"%g\" height=\"%g\" fill=\"%s\"/>\n" width height surface;
  let n = Array.length all_times in
  panel "pbpk-range-full" n;
  (* The first-hours panel, only when the run goes past it: the steps up to
     [early_hours] after the start (the slack keeps a step landing on it). *)
  let t0 = all_times.(0) in
  if all_times.(n - 1) -. t0 > early_hours +. 1e-9 then begin
    let early_n =
      Array.fold_left
        (fun k t -> if t -. t0 <= early_hours +. 1e-9 then k + 1 else k)
        0 all_times
    in
    if early_n >= 2 then panel "pbpk-range-early" early_n
  end;
  (* Shared by every panel: x-axis title and legend. *)
  add
    "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"middle\" fill=\"%s\">Time \
     (hours)</text>\n"
    (margin_left +. (plot_w /. 2.))
    (height -. 6.) text_primary;
  List.iteri
    (fun i name ->
      let ly = margin_top +. 12. +. (float_of_int i *. 20.) in
      let lx = margin_left +. plot_w +. 16. in
      add
        "<line x1=\"%.2f\" y1=\"%.2f\" x2=\"%.2f\" y2=\"%.2f\" stroke=\"%s\" \
         stroke-width=\"2\" stroke-linecap=\"round\"/>\n"
        lx ly (lx +. 16.) ly series_colors.(i);
      add "<text x=\"%.2f\" y=\"%.2f\" fill=\"%s\">%s</text>\n" (lx +. 22.)
        (ly +. 4.) text_primary
        (escape (display_name name)))
    names;
  add "</svg>\n";
  Buffer.contents b

(** [save_svg path s] writes [to_svg s] to [path], replacing any existing file.
*)
let save_svg path s =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc (to_svg s))
