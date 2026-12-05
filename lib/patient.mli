type four_compartments = {
  blood : float;
  liver : t;
  kidneys : t;
  remaining_tissues : t;
}

(* Estimates a compartment's volume in liters using body weight in kg *)
val estimate_blood_volume_l : weight_kg:float -> compartment -> float

(** Estimates total cardiac output in lph *)
val estimate_cardiac_output_lph :
  weight_kg:float -> height_cm:float -> bpm:float -> float

(* Estimates a the patien's blood flow based on cardiac output *)
val blood_flow_lph : t -> float

val create_four_compartments :
  weight_kg:float ->
  height_cm:float ->
  bpm:float ->
  liver:tissue ->
  kidneys:tissue ->
  remaining_tissues:tissue ->
  four_compartments
(** Calculates each tissue KP value and configures it for blood exchanges *)

(*This is a list of the organs and their partition coefficients to be passed dynamics to read*)
val predict_partition_coefficients :
  lipids -> neutral_drug -> tissue list -> (string * float) list
(** Returns the tissue names and tissue to total plasma KP values in input order
*)