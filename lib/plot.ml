(* Chart geometry in SVG user units. The plot area is the rectangle left of
   the legend and above the x-axis labels. *)
let width = 640.
let height = 360.
let margin_left = 56.
let margin_right = 120.
let margin_top = 16.
let margin_bottom = 44.
let plot_w = width -. margin_left -. margin_right
let plot_h = height -. margin_top -. margin_bottom

(* Colors: compartment [i] always gets [series_colors.(i)], so an organ keeps
   its color across runs. Text uses the text inks, never a series color. *)
let series_colors =
  [|
    "#257de0"; "#f47230"; "#00b894"; "#f2a600";
    "#ee7fac"; "#008a17"; "#6a4ce2"; "#ec4647";
  |]

let max_series = Array.length series_colors
let surface = "#ffffff"
let grid = "#e5e5e5"
let text_primary = "#191919"
let text_secondary = "#666666"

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

(* [ticks lo hi] is about five evenly spaced round values (steps of 1, 2 or 5
   times a power of ten) whose first is <= [lo] and last is >= [hi]. *)
let ticks lo hi =
  let hi = if hi <= lo then lo +. 1. else hi in
  let raw = (hi -. lo) /. 5. in
  let mag = 10. ** Float.round (floor (log10 raw)) in
  let r = raw /. mag in
  let step =
    mag
    *. (if r <= 1. then 1. else if r <= 2. then 2. else if r <= 5. then 5.
        else 10.)
  in
  (* The small slack keeps rounding error from adding an extra empty step. *)
  let first = floor ((lo /. step) +. 1e-9) and last = ceil ((hi /. step) -. 1e-9) in
  List.init
    (int_of_float (last -. first) + 1)
    (fun i -> (first +. float_of_int i) *. step)

let to_svg s =
  let names = State.names (Data.final s) in
  if List.length names > max_series then
    invalid_arg
      (Printf.sprintf "Plot.to_svg: at most %d compartments" max_series);
  let times = Data.times s in
  let series = List.map (fun n -> (n, Data.concentrations_of n s)) names in
  let xt = ticks (List.hd times) (List.nth times (List.length times - 1)) in
  let cmax =
    List.fold_left (fun m (_, cs) -> List.fold_left Float.max m cs) 0. series
  in
  let yt = ticks 0. cmax in
  let last l = List.nth l (List.length l - 1) in
  let x0 = List.hd xt and x1 = last xt and y0 = List.hd yt and y1 = last yt in
  let sx t = margin_left +. ((t -. x0) /. (x1 -. x0) *. plot_w) in
  let sy c = margin_top +. plot_h -. ((c -. y0) /. (y1 -. y0) *. plot_h) in
  let b = Buffer.create 4096 in
  let add fmt = Printf.bprintf b fmt in
  add
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %g %g\" \
     width=\"%g\" height=\"%g\" role=\"img\" aria-label=\"Concentration \
     (mg/L) over time (h) by compartment\" font-family=\"system-ui, \
     sans-serif\" font-size=\"12\">\n"
    width height width height;
  add "<rect width=\"%g\" height=\"%g\" fill=\"%s\"/>\n" width height surface;
  (* Horizontal gridlines with y-axis labels. *)
  List.iter
    (fun v ->
      let y = sy v in
      add
        "<line x1=\"%.2f\" y1=\"%.2f\" x2=\"%.2f\" y2=\"%.2f\" stroke=\"%s\" \
         stroke-width=\"1\"/>\n"
        margin_left y (margin_left +. plot_w) y grid;
      add
        "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"end\" fill=\"%s\">%g</text>\n"
        (margin_left -. 8.) (y +. 4.) text_secondary v)
    yt;
  (* X-axis labels under the baseline. *)
  List.iter
    (fun v ->
      add
        "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"middle\" fill=\"%s\">%g</text>\n"
        (sx v) (margin_top +. plot_h +. 18.) text_secondary v)
    xt;
  add
    "<text x=\"%.2f\" y=\"%.2f\" text-anchor=\"middle\" fill=\"%s\">Time \
     (h)</text>\n"
    (margin_left +. (plot_w /. 2.)) (height -. 6.) text_primary;
  add
    "<text transform=\"translate(14 %.2f) rotate(-90)\" text-anchor=\"middle\" \
     fill=\"%s\">Concentration (mg/L)</text>\n"
    (margin_top +. (plot_h /. 2.)) text_primary;
  (* One line per compartment, then its legend entry. *)
  List.iteri
    (fun i (name, cs) ->
      let color = series_colors.(i) in
      let points =
        List.map2 (fun t c -> Printf.sprintf "%.2f,%.2f" (sx t) (sy c)) times cs
      in
      let tmax, cmax = Data.peak name s in
      add
        "<polyline fill=\"none\" stroke=\"%s\" stroke-width=\"2\" \
         stroke-linejoin=\"round\" stroke-linecap=\"round\" \
         points=\"%s\"><title>%s: peak %g mg/L at %g h</title></polyline>\n"
        color (String.concat " " points) (escape name) cmax tmax;
      let ly = margin_top +. 12. +. (float_of_int i *. 20.) in
      let lx = margin_left +. plot_w +. 16. in
      add
        "<line x1=\"%.2f\" y1=\"%.2f\" x2=\"%.2f\" y2=\"%.2f\" stroke=\"%s\" \
         stroke-width=\"2\" stroke-linecap=\"round\"/>\n"
        lx ly (lx +. 16.) ly color;
      add "<text x=\"%.2f\" y=\"%.2f\" fill=\"%s\">%s</text>\n" (lx +. 22.)
        (ly +. 4.) text_primary (escape name))
    series;
  add "</svg>\n";
  Buffer.contents b

let save_svg path s =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc (to_svg s))
