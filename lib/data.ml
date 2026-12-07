(* AF: [states] is the time series whose i-th point is the i-th state of
   [states].

   RI: [states] is non-empty, times are non-decreasing, and every state has the
   same compartment names as the first. *)
type t = State.t list

(** [of_states states] is the series of [states]. Raises [Invalid_argument] if
    [states] is empty, the times decrease, or the states have different
    compartment names. *)
let of_states states =
  match states with
  | [] -> invalid_arg "Data.of_states: empty series"
  | s0 :: _ ->
      let names = State.names s0 in
      let rec check prev = function
        | [] -> ()
        | s :: rest ->
            if State.names s <> names then
              invalid_arg "Data.of_states: compartments differ";
            if State.time s < prev then
              invalid_arg "Data.of_states: times decrease";
            check (State.time s) rest
      in
      check (State.time s0) states;
      states

(** [states s] is the states of [s], in time order. *)
let states s = s

(** [length s] is the number of states in [s]. *)
let length = List.length

(** [times s] is the time (h) of each state in [s], in order. *)
let times s = List.map State.time s

(** [final s] is the last state in [s]. *)
let final s = List.nth s (List.length s - 1)

(** [amounts_of name s] is the amount (mg) in compartment [name] at each step.
    Raises [Not_found] if there is no such compartment. *)
let amounts_of name s =
  let i = State.index_of name (List.hd s) in
  List.map (fun st -> (State.amounts st).(i)) s

(** [concentrations_of name s] is the concentration (mg/L) in compartment [name]
    at each step. Raises [Not_found] if there is no such compartment. *)
let concentrations_of name s =
  let i = State.index_of name (List.hd s) in
  List.map (fun st -> (State.concentrations st).(i)) s

(** [peak name s] is [(tmax, cmax)]: the highest concentration (mg/L) reached in
    compartment [name] and the time (h) it is first reached. Raises [Not_found]
    if there is no such compartment. *)
let peak name s =
  match List.combine (times s) (concentrations_of name s) with
  | [] -> assert false (* RI: s is non-empty *)
  | first :: rest ->
      (* Strict [>] keeps the earliest time when the maximum repeats. *)
      List.fold_left
        (fun ((_, best) as acc) ((_, c) as p) -> if c > best then p else acc)
        first rest

(** [to_csv s] is [s] as CSV text: header
    [time,<name>_mg...,<name>_mg_per_l...,eliminated_mg], then one row per
    state. *)
let to_csv s =
  let names = State.names (List.hd s) in
  let f = Printf.sprintf "%g" in
  let floats a = List.map f (Array.to_list a) in
  let header =
    ("time" :: List.map (fun n -> n ^ "_mg") names)
    @ List.map (fun n -> n ^ "_mg_per_l") names
    @ [ "eliminated_mg" ]
  in
  let row st =
    (f (State.time st) :: floats (State.amounts st))
    @ floats (State.concentrations st)
    @ [ f (State.eliminated st) ]
  in
  String.concat "\n" (List.map (String.concat ",") (header :: List.map row s))
  ^ "\n"

(** [summary_csv s] is CSV text with header [compartment,tmax_h,cmax_mg_per_l],
    then one row per compartment in compartment order, giving that compartment's
    {!peak}. *)
let summary_csv s =
  let f = Printf.sprintf "%g" in
  let row name =
    let tmax, cmax = peak name s in
    String.concat "," [ name; f tmax; f cmax ]
  in
  String.concat "\n"
    ("compartment,tmax_h,cmax_mg_per_l"
    :: List.map row (State.names (List.hd s)))
  ^ "\n"

(** [save_csv path s] writes [to_csv s] to [path], replacing any existing file.
*)
let save_csv path s =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc (to_csv s))
