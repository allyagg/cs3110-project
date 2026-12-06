(** Line charts of simulation results, as standalone SVG documents.

    The chart shows concentration (mg/L) against time (h) on linear axes, with
    one line per compartment in compartment order and a legend naming each
    line. A browser can display the result directly, so the GUI can insert it
    into the page or link to a saved file. *)

val max_series : int
(** The most compartments a chart can show, one fixed color each (8). *)

val to_svg : Data.t -> string
(** [to_svg s] is an SVG line chart of every compartment's concentration in
    [s]. Hovering a line shows its compartment's peak. Raises
    [Invalid_argument] if [s] has more than {!max_series} compartments. *)

val save_svg : string -> Data.t -> unit
(** [save_svg path s] writes [to_svg s] to [path], replacing any existing
    file. *)
