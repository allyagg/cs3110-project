(* AF: [{ names; volumes; amounts; time; eliminated }] is the snapshot at [time]
   where compartment [i] is called [names.(i)], has volume [volumes.(i)] L and
   holds [amounts.(i)] mg, and [eliminated] mg have left the body.

   RI: the three arrays have the same length >= 1; names are distinct; volumes
   are positive. Arrays are never exposed or mutated after creation. *)
type t = {
  names : string array;
  volumes : float array;
  amounts : float array;
  time : float;
  eliminated : float;
}

(** [check_amounts amounts] is [()] if every element of [amounts] is finite and
    non-negative. Raises [Invalid_argument] otherwise. *)
let check_amounts amounts =
  Array.iter
    (fun x ->
      if (not (Float.is_finite x)) || x < 0. then
        invalid_arg "State: amounts must be finite and non-negative")
    amounts

(** [create ~names ~volumes amounts] is the state at time 0 with nothing
    eliminated yet. Raises [Invalid_argument] if the lists have different
    lengths or are empty, a name repeats, a volume is not positive, or an amount
    is negative or not finite. *)
let create ~names ~volumes amounts =
  let names = Array.of_list names
  and volumes = Array.of_list volumes
  and amounts = Array.of_list amounts in
  let n = Array.length names in
  if n = 0 then invalid_arg "State.create: need at least one compartment";
  if Array.length volumes <> n || Array.length amounts <> n then
    invalid_arg "State.create: length mismatch";
  if List.length (List.sort_uniq compare (Array.to_list names)) <> n then
    invalid_arg "State.create: duplicate compartment name";
  Array.iter
    (fun v ->
      if (not (Float.is_finite v)) || v <= 0. then
        invalid_arg "State.create: volumes must be positive")
    volumes;
  check_amounts amounts;
  { names; volumes; amounts; time = 0.; eliminated = 0. }

(** [update ~time ~eliminated amounts s] has the same compartments as [s] with
    new values. Raises [Invalid_argument] on a length mismatch. *)
let update ~time ~eliminated amounts s =
  if Array.length amounts <> Array.length s.amounts then
    invalid_arg "State.update: length mismatch";
  { s with amounts = Array.copy amounts; time; eliminated }

(** [time s] is the simulation time (h) of [s]. *)
let time s = s.time

(** [size s] is the number of compartments in [s]. *)
let size s = Array.length s.amounts

(** [names s] is the compartment names of [s], in compartment order. *)
let names s = Array.to_list s.names

(** [index_of name s] is the index of the compartment called [name] in [s].
    Raises [Not_found] if no compartment has that name. *)
let index_of name s =
  let rec find i =
    if i >= Array.length s.names then raise Not_found
    else if s.names.(i) = name then i
    else find (i + 1)
  in
  find 0

(** [amounts s] is a fresh copy of the amounts (mg) in [s], so callers cannot
    change [s]. *)
let amounts s = Array.copy s.amounts

(** [concentrations s] is each compartment's amount divided by its volume
    (mg/L). *)
let concentrations s = Array.map2 ( /. ) s.amounts s.volumes

(** [eliminated s] is the total drug (mg) that has left the body so far. *)
let eliminated s = s.eliminated

(** [total_in_body s] is the total drug (mg) across all compartments of [s]. *)
let total_in_body s = Array.fold_left ( +. ) 0. s.amounts

(** [total_mass s] is [total_in_body s +. eliminated s]. Constant when mass is
    conserved. *)
let total_mass s = total_in_body s +. s.eliminated
