(** Line charts of simulation results, as standalone SVG documents.

    The chart shows concentration (mg/L) against time (h), with time on a
    linear axis. Concentration is on a log axis by default, so both the fast
    distribution phase and the slow elimination phase stay readable. The log
    axis spans whole decades, at most four below the highest concentration;
    zero and smaller values are left off it. A linear axis from zero is also
    included; see {!linear_class}. Each concentration tick has a light
    gridline, with fainter minor gridlines between them (2-9 times each power
    of ten on the log axis, halfway between ticks on the linear one). Time
    ticks adapt to the range shown: the finest of 0.01, 0.02, 0.05, 0.1,
    0.25, 0.5, 1, 2, 3, 6, 12 or 24 h giving at most 12 intervals, e.g. every
    2 h over 24 h and every 0.25 h over 2 h. There is one line per compartment in
    compartment order and a legend naming each line, with underscores in
    names shown as spaces. A browser can display the result directly, so the
    GUI can insert it into the page or link to a saved file. *)

val max_points : int
(** Each line is drawn through at most about this many points (300), plus one
    peak point per compartment. A series with more time steps is downsampled
    for drawing only: the first and last steps and each compartment's peak are
    always kept, and the rest are the steps nearest log-spaced times (dense
    early, where concentrations change fastest) and evenly spaced times. A
    series with at most [max_points] steps is drawn in full. {!Data} and its
    CSV keep every step. *)

val max_series : int
(** The most compartments a chart can show, one fixed color each (8). *)

val linear_class : string
(** ["pbpk-linear"]. The chart holds both a log-scale and a linear-scale
    version of its y-axis and lines, drawn from the same points. It shows the
    log scale unless its root [<svg>] element has this class, which a page
    adds or removes to switch scales. The chart's own CSS rules all start
    with [.pbpk-plot], its root class, so they do not affect the page. *)

val early_hours : float
(** [2.]: the length (h) of the chart's first-hours view; see {!early_class}. *)

val early_class : string
(** ["pbpk-early"]. When the run lasts longer than {!early_hours}, the chart
    also holds a second view of its first {!early_hours} hours, with the time
    axis limited to them and both y axes fitted to the concentrations in that
    window. It shows the full run unless its root [<svg>] element has this
    class. A shorter run has no such view: the chart then has no element of
    class ["pbpk-range-early"], and the class changes nothing. Works together
    with {!linear_class}. *)

val to_svg : Data.t -> string
(** [to_svg s] is an SVG line chart of every compartment's concentration in
    [s]. Hovering a line shows its compartment's peak. Raises
    [Invalid_argument] if [s] has more than {!max_series} compartments. *)

val save_svg : string -> Data.t -> unit
(** [save_svg path s] writes [to_svg s] to [path], replacing any existing
    file. *)
