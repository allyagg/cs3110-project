(* engine.ml *)

let validate_amounts label amounts =
  Array.iter
    (fun amount ->
      if not (Float.is_finite amount) || amount < 0. then
        invalid_arg (label ^ " must be finite and non-negative"))
    amounts

(* Calculate the rate of change of drug amounts. *)
let rates (dynamics : Dynamics.t) (amounts : float array) =
  validate_amounts "Engine.rates: amounts" amounts;
  Dynamics.rates dynamics amounts

(* Advance the simulation by one Euler timestep. *)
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


(* Run the simulation and return the full trajectory. *)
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

(* Run the simulation while preserving the State snapshot representation. *)
let run_states dynamics initial_state duration step_size =
  let initial_amounts = State.amounts initial_state in
  let trajectory = run dynamics initial_amounts duration step_size in
  let _, states, _ =
    List.fold_left
      (fun (previous, states, eliminated) (time, amounts) ->
        let previous_amounts =
          match states with
          | state :: _ -> State.amounts state
          | [] -> previous
        in
        let before =
          Array.fold_left ( +. ) 0. previous_amounts
        in
        let after = Array.fold_left ( +. ) 0. amounts in
        let eliminated = eliminated +. max 0. (before -. after) in
        let state =
          State.update ~time ~eliminated amounts initial_state
        in
        (amounts, state :: states, eliminated))
      (initial_amounts, [], 0.) trajectory
  in
  List.rev states
