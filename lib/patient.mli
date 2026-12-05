(** One patient: blood volume, cardiac output, and the organ compartments
    (described by {!Organ}) that exchange drug with blood. *)

type t
(** A configured patient. *)

val organ_order : Organ.compartment list
(** Order of the organs in {!organs}: [Liver; Kidneys; Remaining_tissues]. *)

val blood_volume_nadler : sex:string -> height_m:float -> weight_kg:float -> float
(** Blood volume (L) by Nadler's equation. Height in m, weight in kg. Sex "X"
    averages the male and female equations. Raises [Invalid_argument] for any
    other sex. *)

val compute_blood_flow_l_per_h : sex:string -> heart_rate_bpm:float -> float
(** Cardiac output (L/h) = heart rate * stroke volume, using rough resting
    stroke volumes by sex. *)

val configure :
  ?plasma_unbound_fraction:float ->
  ?plasma_lipids:Organ.lipids ->
  tissue_data_path:string ->
  smiles:string ->
  weight_kg:float ->
  height_m:float ->
  sex:string ->
  heart_rate_bpm:float ->
  unit ->
  t
(** Build a patient: logP from [smiles] (via {!Organ.log_p_of_smiles}), each
    organ's tissue data and volume from [tissue_data_path], each organ's Kp,
    blood volume, and cardiac output. [plasma_unbound_fraction] is drug
    specific (default 1.0 = no plasma binding). Raises [Invalid_argument] on
    invalid inputs or missing tissue data. *)

(** {1 Accessors} *)

val blood_volume_l : t -> float
val blood_flow_l_per_h : t -> float

val organs : t -> Organ.t array
(** A copy of the organs, in {!organ_order}. *)

val organ_of : t -> Organ.compartment -> Organ.t option
(** The organ for a compartment; [None] for [Blood]. *)
