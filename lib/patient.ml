(* AF: [{ blood_volume_l; blood_flow_l_per_h; organs }] is a patient whose blood
   volume is [blood_volume_l] L, whose cardiac output is [blood_flow_l_per_h]
   L/h, and whose organ [organ_order.(i)] is [organs.(i)]. Blood is not in the
   array. RI: volumes and flows are finite and positive; [organs] has one entry
   per element of [organ_order], in that order. *)
type t = {
  blood_volume_l : float;
  blood_flow_l_per_h : float;
  organs : Organ.t array;
}

let organ_order = [ Organ.Liver; Organ.Kidneys; Organ.Remaining_tissues ]

let check_positive label value =
  if (not (Float.is_finite value)) || value <= 0. then
    invalid_arg ("Patient: " ^ label ^ " has to be finite and positive")

let blood_volume_nadler ~sex ~height_m ~weight_kg =
  let h3 = height_m ** 3. in
  let male = (0.3669 *. h3) +. (0.03219 *. weight_kg) +. 0.6041 in
  let female = (0.3561 *. h3) +. (0.03308 *. weight_kg) +. 0.1833 in
  match String.uppercase_ascii sex with
  | "M" -> male
  | "F" -> female
  | "X" -> (male +. female) /. 2.
  | _ -> invalid_arg "Patient: sex must be M, F, or X"

let compute_blood_flow_l_per_h ~sex ~heart_rate_bpm =
  let stroke_volume_l =
    match String.uppercase_ascii sex with
    | "M" -> 0.070
    | "F" -> 0.060
    | "X" -> 0.065
    | _ -> invalid_arg "Patient: sex must be M, F, or X"
  in
  heart_rate_bpm *. stroke_volume_l *. 60.

let check_sex sex =
  match String.uppercase_ascii sex with
  | "M" | "F" | "X" -> ()
  | _ -> invalid_arg "Patient: sex must be M, F, or X"

let assumed_serum_creatinine_mg_per_dl = 1.0

let renal_clearance_l_per_h ~sex ~age_years ~weight_kg =
  check_sex sex;
  check_positive "age" age_years;
  check_positive "weight" weight_kg;
  let sex_factor =
    match String.uppercase_ascii sex with
    | "F" -> 0.85
    | "X" -> (1. +. 0.85) /. 2.
    | _ -> 1.
  in
  (* Cockcroft-Gault, in mL/min; it reaches zero at age 140. *)
  let ml_per_min =
    Float.max 0. (140. -. age_years)
    *. weight_kg *. sex_factor
    /. (72. *. assumed_serum_creatinine_mg_per_dl)
  in
  ml_per_min *. 60. /. 1000.

let reference_liver_blood_flow_l_per_h = 90.
let reference_weight_kg = 70.

let hepatic_clearance_l_per_h ~weight_kg =
  check_positive "weight" weight_kg;
  reference_liver_blood_flow_l_per_h *. weight_kg /. reference_weight_kg

(* Each organ: display name, row name in tissue_data.csv, clearance type. Same
   order as [organ_order]. *)
let organ_rows =
  [
    ("liver", "liver", Organ.Hepatic);
    ("kidneys", "kidney", Organ.Renal);
    ("remaining tissues", "rest", Organ.No_clearance);
  ]

(** Step 1: SMILES -> logP, using RDKit (Crippen MolLogP) through python3. *)
let log_p_of_smiles ?(script = "data/rdkit_logp.py") smiles =
  match Rdkit.log_p ~python:"python3" ~script ~smiles with
  | Ok value -> value
  | Error msg -> invalid_arg ("Organ: " ^ msg)

let configure ?(plasma_unbound_fraction = 1.0)
    ?(plasma_lipids = Organ.default_plasma_lipids) ~tissue_data_path ~smiles
    ~weight_kg ~height_m ~sex ~heart_rate_bpm () =
  check_positive "weight" weight_kg;
  check_positive "height" height_m;
  check_positive "heart rate" heart_rate_bpm;
  let log_p = log_p_of_smiles smiles in
  let predict =
    Organ.partition_predictor plasma_lipids
      { Drug.log_p; plasma_unbound_fraction }
  in
  let table = Organ.load_tissue_table tissue_data_path in
  let build (name, csv_name, clearance) =
    let tissue = Organ.tissue_of_table table ~csv_name ~name ~clearance in
    Organ.create ~tissue
      ~volume_l:(Organ.organ_volume_l table ~csv_name ~weight_kg)
      ~partition_coefficient:(predict tissue) ()
  in
  let blood_volume_l = blood_volume_nadler ~sex ~height_m ~weight_kg in
  let blood_flow_l_per_h = compute_blood_flow_l_per_h ~sex ~heart_rate_bpm in
  check_positive "blood volume in liters" blood_volume_l;
  check_positive "blood flow" blood_flow_l_per_h;
  {
    blood_volume_l;
    blood_flow_l_per_h;
    organs = Array.of_list (List.map build organ_rows);
  }

let blood_volume_l p = p.blood_volume_l
let blood_flow_l_per_h p = p.blood_flow_l_per_h
let organs p = Array.copy p.organs

let organ_of p c =
  let rec find i = function
    | [] -> None
    | x :: rest -> if x = c then Some p.organs.(i) else find (i + 1) rest
  in
  find 0 organ_order
