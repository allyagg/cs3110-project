(** Words to know / defs to understand are in descriptions. I just copied
    definitons from Google as I know nothing about biological pathways, so I
    hope this can help everyone understand what terms in organ do and are! *)


(**Below are custom types to be used for to describe organ tissue. For our model,
clearance type, name, and the lipid break down *)

(** Available organs for experiment *)
type compartment_name =
  | Blood
  | Liver
  | Kidneys
  | Remaining_tissues

(** What category of clearance an organ has, including no clearance. *)
type clearance =
  | No_clearance
  | Hepatic
  (* Hepatic Clearance: the volume of blood perfusing the liver that is
     completely cleared of a drug or substance per unit of time*)
  | Renal
  (* Renal Clearance: the volume of blood plasma from which a substance is
   completely removed by the kidneys and excreted into urine per unit of time*)

(** lipid composition breakdown *)
type lipids_comp = {
  neutral_lipid_fraction : float;
  neutral_phospholipid_fraction : float;
}


(**  This type represents one (1) organ.
A row in the tissue table in tissue_data.csv. Lipid_mass_percent is on a 0 -
    100 scale. water_fraction combines cellular water. lipoprotein_ratio is the
    cellular lipoprotein cocentration in tissue over plasma concentrations. 
    IMPORTANT TODO::
    *)
type organ = {
  organ_name : compartment_name;
  organ_volume_l : float;
  organ_lipid_mass_percent : float;
  organ_water_fraction : float;
  lipids_comp : lipids_comp;
  lipoprotein_ratio : float;
  clearance : clearance;
  partition_coefficient : float;
}

(** this is the data structure that will represents blood *)
type blood = {
  volume_l : float;
  flow_rate_l_min : float;
}

(** !!! IMPORTANT!!! Added this after looking at main / GUI. Unsure if needed /
    necessary but talk in meeting about this!!!*)
(** EDITS BASED ON MS2 and JULIA*)

val tissue : t -> tissue
val volume_l : t -> float
val connections : t -> compartment list
val partition_coefficient : t -> float
val compartment_order : compartment list
(** Input order used for simulation array *)

