val rates : Dynamics.t -> float array -> float array
(** [rates dynamics amounts] computes the rate of change for each compartment. *)

val step : Dynamics.t -> float array -> float -> float array
(** [step dynamics amounts dt] advances [amounts] by one Euler step of size
    [dt]. *)

val run :
  Dynamics.t ->
  float array ->
  float ->
  float ->
  (float * float array) list
(** [run dynamics initial_amounts duration step_size] returns the initial state
    and each subsequent state in the simulation trajectory. *)

val run_states : Dynamics.t -> State.t -> float -> float -> State.t list
(** [run_states dynamics initial_state duration step_size] runs the simulation
    and returns immutable State snapshots, including drug eliminated from the
    body. The State and Dynamics compartment counts must match. *)