(** One patient: blood volume, cardiac output, and the organ compartments
    (described by Organ) that exchange drug with blood. *)

type t
(** A configured patient. *)

val organ_order : Organ.compartment list
(** Order of the organs in organs: [Liver; Kidneys; Remaining_tissues]. *)

val blood_volume_nadler :
  sex:string -> height_m:float -> weight_kg:float -> float
(** Blood volume (L) by Nadler's equation. Height in m, weight in kg. Sex "X"
    averages the male and female equations. Raises [Invalid_argument] for any
    other sex. *)

val compute_blood_flow_l_per_h : sex:string -> heart_rate_bpm:float -> float
(** Cardiac output (L/h) = heart rate * stroke volume, using rough resting
    stroke volumes by sex. *)

val assumed_serum_creatinine_mg_per_dl : float
(** Serum creatinine (mg/dL) assumed by {!renal_clearance_l_per_h}: 1.0, a
    typical adult value, since the GUI does not ask for it. *)

val renal_clearance_l_per_h :
  sex:string -> age_years:float -> weight_kg:float -> float
(** Estimated renal clearance (L/h) for an organ-level elimination rate: the
    glomerular filtration rate from the Cockcroft-Gault equation,
    [(140 - age) * weight / (72 * serum creatinine)] mL/min, times 0.85 for sex
    "F" and 0.925 (the average of the two) for sex "X", converted to L/h. Uses
    {!assumed_serum_creatinine_mg_per_dl}. Gives 0 for ages of 140 or more.
    Drug-specific effects (partition into tissue) are handled separately by the
    Kp in the rate matrix. Raises [Invalid_argument] if [sex] is not M, F, or X,
    or if [age_years] or [weight_kg] is not finite and positive. *)

val reference_liver_blood_flow_l_per_h : float
(** Liver blood flow (L/h) of a {!reference_weight_kg} adult: 90 L/h. *)

val reference_weight_kg : float
(** Body weight (kg) of the reference adult: 70 kg. *)

val log_p_of_smiles : ?script:string -> string -> float
(** logP of a SMILES string using RDKit through [python3]. Raises
    [Invalid_argument] if the SMILES is invalid or RDKit is unavailable. *)

val hepatic_clearance_l_per_h : weight_kg:float -> float
(** Estimated hepatic clearance (L/h): liver blood flow, scaled linearly from
    {!reference_liver_blood_flow_l_per_h} at {!reference_weight_kg}. This
    assumes the liver extracts all drug that reaches it. Raises
    [Invalid_argument] if [weight_kg] is not finite and positive. *)

val configure :
  ?log_p:float ->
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
(** Build a patient: logP from [smiles] (via Organ.log_p_of_smiles) unless
    [log_p] gives it already, each
    organ's tissue data and volume from [tissue_data_path], each organ's Kp,
    blood volume, and cardiac output. [plasma_unbound_fraction] is drug specific
    (default 1.0 = no plasma binding). Raises [Invalid_argument] on invalid
    inputs or missing tissue data. *)

val blood_volume_l : t -> float
val blood_flow_l_per_h : t -> float

val organs : t -> Organ.t array
(** A copy of the organs, in organ_order}. *)

val organ_of : t -> Organ.compartment -> Organ.t option
(** The organ for a compartment; [None] for [Blood]. *)
