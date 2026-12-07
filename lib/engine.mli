val rates : Dynamics.t -> float array -> float array
(** [rates dynamics amounts] returns the rate of change in mg/h for each
    compartment in [amounts] as computed by [dynamics]. Raises
    [Invalid_argument] if an amount is negative or non-finite, or if the array
    length does not match the number of compartments in [dynamics]. *)

val step : Dynamics.t -> float array -> float -> float array
(** [step dynamics amounts dt] returns a fresh array containing one explicit
    Euler step of size [dt] hours from [amounts]. Amounts and the resulting
    values are in mg. Raises [Invalid_argument] if [dt] is not positive and
    finite, the input amounts are invalid, the dimensions do not match, or the
    step produces an invalid amount. *)

val run :
  Dynamics.t ->
  float array ->
  float ->
  float ->
  (float * float array) list
(** [run dynamics initial_amounts duration step_size] returns the simulation
    trajectory as [(time, amounts)] pairs, including the initial point at time
    zero and a final point at or within floating-point tolerance of [duration].
    Times and step sizes are in hours; amounts are in mg. The last step may be
    shorter than [step_size]. Raises [Invalid_argument] for an invalid duration,
    step size, initial amount, or dimension mismatch, and when the run would
    require more than 100,000 steps. The input array is not modified. *)

val run_states : Dynamics.t -> State.t -> float -> float -> State.t list
(** [run_states dynamics initial_state duration step_size] returns the
    simulation trajectory as immutable [State.t] snapshots, including the
    initial snapshot and the final one at or within floating-point tolerance of
    [duration]. Each snapshot retains the initial state's compartment names and
    volumes and records cumulative drug eliminated from the body. Times and
    step sizes are in hours; amounts and eliminated drug are in mg. Raises
    [Invalid_argument] if the State and Dynamics compartment counts differ or
    if [run] rejects the simulation inputs. *)