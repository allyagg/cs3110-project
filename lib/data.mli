(** Time series of simulation results: one {!State.t} per time step. *)

type t
(** A run's states in time order, all with the same compartments. *)

val of_states : State.t list -> t
(** [of_states states] is the series of [states]. Raises [Invalid_argument] if
    [states] is empty, the times decrease, or the states have different
    compartment names. *)

val states : t -> State.t list
(** [states s] is the states of [s], in time order. *)

val length : t -> int
(** [length s] is the number of states in [s]. *)

val times : t -> float list
(** [times s] is the time (h) of each state in [s], in order. *)

val final : t -> State.t
(** [final s] is the last state in [s]. *)

val amounts_of : string -> t -> float list
(** [amounts_of name s] is the amount (mg) in compartment [name] at each step.
    Raises [Not_found] if there is no such compartment. *)

val concentrations_of : string -> t -> float list
(** [concentrations_of name s] is the concentration (mg/L) in compartment [name]
    at each step. Raises [Not_found] if there is no such compartment. *)

val peak : string -> t -> float * float
(** [peak name s] is [(tmax, cmax)]: the highest concentration (mg/L) reached in
    compartment [name] and the time (h) it is first reached. Raises [Not_found]
    if there is no such compartment. *)

val to_csv : t -> string
(** [to_csv s] is [s] as CSV text: header
    [time,<name>_mg...,<name>_mg_per_l...,eliminated_mg], then one row per
    state. *)

val summary_csv : t -> string
(** [summary_csv s] is CSV text with header [compartment,tmax_h,cmax_mg_per_l],
    then one row per compartment in compartment order, giving that compartment's
    {!peak}. *)

val save_csv : string -> t -> unit
(** [save_csv path s] writes [to_csv s] to [path], replacing any existing file.
*)
