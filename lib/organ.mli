(** Words to know / defs to understand are in descriptions. I just copied
    definitons from Google as I know nothing about biological pathways, so I
    hope this can help everyone understand what terms in organ do and are! *)

(** Below are custom types to be used for to describe organ tissue. For our
    model, clearance type, name, and the lipid break down *)

(** What category of clearance an organ has, including no clearance. *)
type clearance =
  | No_clearance
  | Hepatic
      (** Hepatic Clearance: the volume of blood perfusing the liver that is
          completely cleared of a drug or substance per unit of time *)
  | Renal
      (** Renal Clearance: the volume of blood plasma from which a substance is
          completely removed by the kidneys and excreted into urine per unit of
          time *)

(** Available compartments for an experiment. *)
type compartment =
  | Blood
  | Liver
  | Kidneys
  | Remaining_tissues

(** Lipid composition breakdown, as fractions of tissue volume (0 to 1). *)
type lipids = {
  neutral_lipid_fraction : float;
  neutral_phospholipid_fraction : float;
}

(** One tissue's composition: a tissue in tissue_data.csv. [lipid_mass_percent]
    is on a 0 - 100 scale. [water_fraction] combines interstitial and cellular
    water. [lipoprotein_ratio] is the cellular lipoprotein concentration in
    tissue over plasma concentration. *)
type tissue = {
  name : string;
  lipid_mass_percent : float;
  water_fraction : float;
  lipids : lipids;
  lipoprotein_ratio : float;
  clearance : clearance;
}

(** Properties of a non-ionizing (neutral) drug. [log_p] is the base-10 log of
    the octanol-to-water partition coefficient. The unbound fraction is in
    (0, 1]. *)
type neutral_drug = {
  log_p : float;
  plasma_unbound_fraction : float;
}

type t
(** One tissue compartment of a patient: its tissue data, volume (L), the
    compartments it exchanges with, and its tissue-to-plasma partition
    coefficient (Kp). *)

type patient_info
(** Blood volume, cardiac output, and the organs [Liver; Kidneys;
    Remaining_tissues] of one patient. *)

(** {1 Partition coefficients} *)

val partition_predictor : lipids -> neutral_drug -> tissue -> float
(** [partition_predictor plasma_lipids drug] is a function giving each tissue's
    Kp for [drug]. Raises [Invalid_argument] on invalid lipid, drug, or tissue
    values. *)

val predict_partition_coefficients :
  lipids -> neutral_drug -> tissue list -> (string * float) list
(** Returns the tissue names and tissue to total plasma Kp values in input
    order. *)

(** {1 Patient configuration} *)

val organ_order : compartment list
(** Order of the organs in {!organs_info}: [Liver; Kidneys; Remaining_tissues]. *)

val default_lipoprotein_ratio : float
val default_plasma_lipids : lipids

val log_p_of_smiles : string -> float
(** logP of a SMILES string using RDKit through [python3]. Raises
    [Invalid_argument] if the SMILES is invalid or RDKit is unavailable. *)

type tissue_table
(** Rows of httk's [tissue.data] for one species, keyed by
    (lowercase tissue, variable). *)

val load_tissue_table : species:string -> string -> tissue_table
(** [load_tissue_table ~species path] reads the long-format CSV at [path]
    (columns Tissue, Species, Reference, variable, value). *)

val tissue_of_table :
  tissue_table -> csv_name:string -> name:string -> clearance:clearance -> tissue

val organ_volume_l : tissue_table -> csv_name:string -> weight_kg:float -> float
(** Organ volume = httk ["Vol (L/kg)"] times body weight. *)

val blood_volume_nadler : sex:string -> height_m:float -> weight_kg:float -> float
(** Blood volume (L) by Nadler's equation. *)

val compute_blood_flow_l_per_h : sex:string -> heart_rate_bpm:float -> float
(** Cardiac output (L/h) = heart rate * stroke volume. *)

val configure_patient :
  ?plasma_unbound_fraction:float ->
  ?plasma_lipids:lipids ->
  ?species:string ->
  tissue_data_path:string ->
  smiles:string ->
  weight_kg:float ->
  height_m:float ->
  sex:string ->
  heart_rate_bpm:float ->
  unit ->
  patient_info
(** Build the patient configuration the model needs. Raises
    [Invalid_argument] on invalid inputs or missing tissue data. *)

(** {1 Accessors} *)

val organ_of : patient_info -> compartment -> t option
(** The organ for a compartment; [None] for [Blood]. *)

val blood_volume_l : patient_info -> float
val blood_flow_l_per_h : patient_info -> float
val organs_info : patient_info -> t array
val tissue : t -> tissue
val volume_l : t -> float
val connections : t -> compartment list
val partition_coefficient : t -> float

val compartment_order : compartment list
(** Input order used for the simulation array:
    [Blood; Liver; Kidneys; Remaining_tissues]. *)

(* Draft redesign from the MS2 notes, kept for the team meeting. Not
   implemented in organ.ml yet.

   type organ = {
     organ_name : compartment;
     organ_volume_l : float;
     organ_lipid_mass_percent : float;
     organ_water_fraction : float;
     lipids_comp : lipids;
     lipoprotein_ratio : float;
     clearance : clearance;
     partition_coefficient : float;
   }

   type blood = {
     volume_l : float;
     flow_rate_l_min : float;
   }
*)
