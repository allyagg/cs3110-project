(* engine.ml *)

(** [validate_amounts label amounts] checks that every amount in [amounts] is
  finite and non-negative. It raises [Invalid_argument] with [label] when an
  amount is invalid. *)
let validate_amounts label amounts =
  Array.iter
    (fun amount ->
      if not (Float.is_finite amount) || amount < 0. then
        invalid_arg (label ^ " must be finite and non-negative"))
    amounts

(** [rates dynamics amounts] returns the rate of change in mg/h for each
  compartment in [amounts] as computed by [dynamics]. It raises
  [Invalid_argument] if an amount is negative or non-finite, or if the array
  length does not match the number of compartments in [dynamics]. *)
let rates (dynamics : Dynamics.t) (amounts : float array) =
  validate_amounts "Engine.rates: amounts" amounts;
  Dynamics.rates dynamics amounts

(** [step dynamics amounts dt] returns a fresh array containing one explicit
  Euler step of size [dt] hours from [amounts]. Amounts and the resulting
  values are in mg. It raises [Invalid_argument] if [dt] is not positive and
  finite, the input amounts are invalid, the dimensions do not match, or the
  step produces an invalid amount. *)
let step dynamics amounts dt =
  if (not (Float.is_finite dt)) || dt <= 0. then
    invalid_arg "Engine.step: timestep must be positive and finite";

  let change = rates dynamics amounts in

  let next_amounts =
    Array.mapi
      (fun i amount -> amount +. dt *. change.(i))
      amounts
  in
  validate_amounts "Engine.step: Euler step produced an amount" next_amounts;
  next_amounts


(** [run dynamics initial_amounts duration step_size] returns the simulation
  trajectory as [(time, amounts)] pairs, including the initial point at time
  zero and a final point at or within floating-point tolerance of [duration].
  Times and step sizes are in hours; amounts are in mg. The last step may be
  shorter than [step_size]. It raises [Invalid_argument] for an invalid
  duration, step size, initial amount, or dimension mismatch, and when the
  run would require more than 100,000 steps. The input array is not modified. *)
let run dynamics initial_amounts duration step_size =
  if (not (Float.is_finite duration)) || duration < 0. then
    invalid_arg "Engine.run: duration must be nonnegative and finite";

  if (not (Float.is_finite step_size)) || step_size <= 0. then
    invalid_arg "Engine.run: timestep must be positive and finite";

  let steps = ceil (duration /. step_size) in
  if not (Float.is_finite steps) || steps > 100_000. then
    invalid_arg "Engine.run: too many simulation steps";

  validate_amounts "Engine.run: initial amounts" initial_amounts;
  let _ = rates dynamics initial_amounts in

  let rec simulate time amounts results =
    (* Stop within rounding of [duration], so float error in [time] cannot add
       a near-zero extra step that repeats the last row. *)
    if duration -. time <= 1e-6 *. step_size then List.rev results
    else
      let dt = min step_size (duration -. time) in

      let next_amounts = step dynamics amounts dt in
      let next_time = time +. dt in
      let next_time = if next_time <= time then duration else next_time in

      simulate next_time next_amounts ((next_time, next_amounts) :: results)
  in

  simulate 0. (Array.copy initial_amounts)
    [ (0., Array.copy initial_amounts) ]

(** [run_states dynamics initial_state duration step_size] returns the
  simulation trajectory as immutable [State.t] snapshots, including the
  initial snapshot and the final one at or within floating-point tolerance of
  [duration]. Each snapshot retains the initial state's compartment names and
  volumes and records cumulative drug eliminated from the body. Times and
  step sizes are in hours; amounts and eliminated drug are in mg. It raises
  [Invalid_argument] if the State and Dynamics compartment counts differ or
  if [run] rejects the simulation inputs. *)
let run_states dynamics initial_state duration step_size =
  if State.size initial_state <> Dynamics.size dynamics then
    invalid_arg "Engine.run_states: State and Dynamics sizes differ";
  let trajectory =
    run dynamics (State.amounts initial_state) duration step_size
  in
  (* Each Euler step removes [dt *. elimination_rate] from the body, using the
     amounts at the start of the step, so accumulate exactly that. *)
  let rec snapshots previous acc = function
    | [] -> List.rev acc
    | (time, amounts) :: rest ->
        let dt = time -. State.time previous in
        let eliminated =
          State.eliminated previous
          +. dt *. Dynamics.elimination_rate dynamics (State.amounts previous)
        in
        let state = State.update ~time ~eliminated amounts previous in
        snapshots state (state :: acc) rest
  in
  match trajectory with
  | [] -> []
  | (time, amounts) :: rest ->
      let first =
        State.update ~time ~eliminated:(State.eliminated initial_state) amounts
          initial_state
      in
      snapshots first [ first ] rest
