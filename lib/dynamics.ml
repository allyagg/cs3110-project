(* AF: [{ transfer; elim }] is the rate matrix K where K(i,j) is
   [transfer.(i).(j)] when i <> j, and K(i,i) is [transfer.(i).(i) -. elim.(i)].

   So [transfer] holds only mass-conserving exchange between compartments, and
   [elim] holds the first-order elimination constant of each compartment.

   RI: [transfer] is square with side [Array.length elim] >= 1; every column of
   [transfer] sums to 0 (up to rounding); off-diagonal entries and [elim] are
   non-negative. Arrays are copied before any change and never exposed. *)
type t = {
  transfer : float array array;
  elim : float array;
}

let size d = Array.length d.elim

let check_index d i =
  if i < 0 || i >= size d then
    invalid_arg (Printf.sprintf "Dynamics: compartment index %d out of range" i)

let check_rate label k =
  if (not (Float.is_finite k)) || k < 0. then
    invalid_arg ("Dynamics: " ^ label ^ " must be finite and non-negative")

let check_positive label x =
  if (not (Float.is_finite x)) || x <= 0. then
    invalid_arg ("Dynamics: " ^ label ^ " must be positive and finite")

let check_amounts name d amounts =
  if Array.length amounts <> size d then
    invalid_arg ("Dynamics." ^ name ^ ": state dimension mismatch")

let create n =
  if n <= 0 then invalid_arg "Dynamics.create: need at least one compartment";
  { transfer = Array.make_matrix n n 0.; elim = Array.make n 0. }

let add_transfer ~from_ ~to_ k d =
  check_index d from_;
  check_index d to_;
  if from_ = to_ then invalid_arg "Dynamics.add_transfer: from_ = to_";
  check_rate "transfer rate" k;
  let transfer = Array.map Array.copy d.transfer in
  transfer.(to_).(from_) <- transfer.(to_).(from_) +. k;
  transfer.(from_).(from_) <- transfer.(from_).(from_) -. k;
  { d with transfer }

let add_elimination i k d =
  check_index d i;
  check_rate "elimination rate" k;
  let elim = Array.copy d.elim in
  elim.(i) <- elim.(i) +. k;
  { d with elim }

let add_perfusion ~blood ~organ ~flow ~blood_volume ~organ_volume ~kp d =
  if blood = organ then invalid_arg "Dynamics.add_perfusion: blood = organ";
  check_rate "flow" flow;
  check_positive "blood volume" blood_volume;
  check_positive "organ volume" organ_volume;
  check_positive "partition coefficient" kp;
  d
  |> add_transfer ~from_:blood ~to_:organ (flow /. blood_volume)
  |> add_transfer ~from_:organ ~to_:blood (flow /. (organ_volume *. kp))

let add_clearance ~organ ~clearance ~organ_volume ~kp d =
  check_rate "clearance" clearance;
  check_positive "organ volume" organ_volume;
  check_positive "partition coefficient" kp;
  add_elimination organ (clearance /. (organ_volume *. kp)) d

let rate i j d =
  check_index d i;
  check_index d j;
  if i = j then d.transfer.(i).(i) -. d.elim.(i) else d.transfer.(i).(j)

let elimination i d =
  check_index d i;
  d.elim.(i)

let rates d amounts =
  check_amounts "rates" d amounts;
  Array.init (size d) (fun i ->
      let row = d.transfer.(i) in
      let sum = ref (-.d.elim.(i) *. amounts.(i)) in
      Array.iteri (fun j k -> sum := !sum +. (k *. amounts.(j))) row;
      !sum)

let elimination_rate d amounts =
  check_amounts "elimination_rate" d amounts;
  let total = ref 0. in
  Array.iteri (fun i k -> total := !total +. (k *. amounts.(i))) d.elim;
  !total

let max_stable_step d =
  let fastest = ref 0. in
  for i = 0 to size d - 1 do
    fastest := max !fastest (d.elim.(i) -. d.transfer.(i).(i))
  done;
  if !fastest > 0. then 1. /. !fastest else Float.infinity
