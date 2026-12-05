type clearance =
  | No_clearance
  | Hepatic
  | Renal

type compartment =
  | Blood
  | Liver
  | Kidneys
  | Remaining_tissues

type lipids = {
  neutral_lipid_fraction : float;
  neutral_phospholipid_fraction : float;
}

type tissue = {
  name : string;
  lipid_mass_percent : float;
  water_fraction : float;
  lipids : lipids;
  lipoprotein_ratio : float;
  clearance : clearance;
}

type neutral_drug = {
  log_p : float;
  plasma_unbound_fraction : float;
}

type t = {
  tissue : tissue;
  volume_l : float;
  connections : compartment list;
  partition_coefficient : float;
}
(** AF: Record descripes one dissue comparment in a model RI: Tissue data are
    valid, volume_l and partition_coefficient are finite positive *)

type patient_info = {
  blood_volume_l : float;
  blood_flow_l_per_h : float;
  organs_info : t array;
}
(** AF: [organs_info.(i)] describes the organ [organ_order.(i)] (Liver, Kidneys,
    Remaining_tissues). Blood is not in the array; its volume is
    [blood_volume_l]. [blood_flow_l_per_h] is cardiac output. RI: all volumes
    and flows are finite and positive. *)

let check_range label upper value =
  if (not (Float.is_finite value)) || value < 0. || value > upper then
    invalid_arg
      (Printf.sprintf "Organ: %S is not in the right range of 0 and %g" label
         upper)

let check_positive label value =
  if (not (Float.is_finite value)) || value <= 0. then
    invalid_arg ("Organ: " ^ label ^ " has to be finite and positive")

let check_lipids water_fraction lipids =
  check_range "neutral lipid fraction" 1. lipids.neutral_lipid_fraction;
  check_range "neutral phospholipid fraction" 1.
    lipids.neutral_phospholipid_fraction;
  let total =
    water_fraction +. lipids.neutral_lipid_fraction
    +. lipids.neutral_phospholipid_fraction
  in
  if total > 1. +. 1e-9 then
    invalid_arg "Organ: water and lipid fractions must sum to at most 1"

let check_tissue tissue =
  if String.trim tissue.name = "" then invalid_arg "Organ: empty tissue name";
  check_range "Lipid mass percent" 100. tissue.lipid_mass_percent;
  check_range "water fraction" 1. tissue.water_fraction;
  check_lipids tissue.water_fraction tissue.lipids;
  check_range "lipoprotein ratio" max_float tissue.lipoprotein_ratio

let lipid_partition p lipids =
  (p *. lipids.neutral_lipid_fraction)
  +. (((0.3 *. p) +. 0.7) *. lipids.neutral_phospholipid_fraction)

let partition_predictor plasma_lipids drug =
  check_lipids 0. plasma_lipids;
  let fu = drug.plasma_unbound_fraction in
  check_positive "plasma unbound fraction" fu;
  if fu > 1. then invalid_arg "Organ: plasma unbound fraction must be <=1";
  let p = 10. ** drug.log_p in
  check_positive "OTW partition coefficient" p;
  let plasma_binding =
    max 0. ((1. /. fu) -. 1. -. lipid_partition p plasma_lipids)
  in
  fun tissue ->
    check_tissue tissue;
    let kpu =
      tissue.water_fraction
      +. lipid_partition p tissue.lipids
      +. (plasma_binding *. tissue.lipoprotein_ratio)
    in
    let kp = fu *. kpu in
    check_positive "tissue to plasma partition coefficient" kp;
    kp

let predict_partition_coefficients plasma_lipids drug tissues =
  let predict = partition_predictor plasma_lipids drug in
  List.map (fun tissue -> (tissue.name, predict tissue)) tissues

(* ------------------------------------------------------------------ *)
(* Patient configuration                                              *)
(* ------------------------------------------------------------------ *)

let organ_order = [ Liver; Kidneys; Remaining_tissues ]

(** Placeholders -- please verify. Neither is in httk's tissue.data. *)
let default_lipoprotein_ratio = 0.1

let default_plasma_lipids =
  { neutral_lipid_fraction = 0.0035; neutral_phospholipid_fraction = 0.00225 }

(** Step 1: SMILES -> logP, using RDKit (Crippen MolLogP) through python3. *)
let log_p_of_smiles smiles =
  if String.trim smiles = "" then invalid_arg "Organ: empty SMILES";
  let script =
    "import sys\n\
     from rdkit import Chem\n\
     from rdkit.Chem import Crippen\n\
     m = Chem.MolFromSmiles(sys.argv[1])\n\
     sys.exit(2) if m is None else print(Crippen.MolLogP(m))"
  in
  let out = Filename.temp_file "logp" ".txt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ())
    (fun () ->
      let cmd =
        Printf.sprintf "python3 -c %s %s > %s 2> /dev/null"
          (Filename.quote script) (Filename.quote smiles) (Filename.quote out)
      in
      if Sys.command cmd <> 0 then
        invalid_arg
          "Organ: could not compute logP (invalid SMILES, or python3/RDKit \
           is unavailable)";
      let ic = open_in out in
      let line =
        Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
            input_line ic)
      in
      match float_of_string_opt (String.trim line) with
      | Some v when Float.is_finite v -> v
      | _ -> invalid_arg "Organ: unreadable logP output from RDKit")

(** Step 2: tissue_data.csv (httk [tissue.data], long format with columns
    Tissue, Species, Reference, variable, value). Only [species] rows are kept;
    if a (tissue, variable) pair repeats, the first row wins. *)
type tissue_table = (string * string, float) Hashtbl.t

let load_tissue_table ~species path : tissue_table =
  match Csv.load path with
  | [] -> invalid_arg "Organ: tissue data file is empty"
  | header :: rows ->
      let col name =
        let rec find i = function
          | [] -> invalid_arg ("Organ: tissue data is missing column " ^ name)
          | h :: _ when String.trim h = name -> i
          | _ :: t -> find (i + 1) t
        in
        find 0 header
      in
      let ti = col "Tissue" and si = col "Species" in
      let vi = col "variable" and xi = col "value" in
      let table = Hashtbl.create 64 in
      let species = String.lowercase_ascii species in
      List.iter
        (fun row ->
          if List.length row > max (max ti si) (max vi xi) then
            let get i = String.trim (List.nth row i) in
            if String.lowercase_ascii (get si) = species then
              match float_of_string_opt (get xi) with
              | None -> ()
              | Some x ->
                  let key = (String.lowercase_ascii (get ti), get vi) in
                  if not (Hashtbl.mem table key) then Hashtbl.add table key x)
        rows;
      table

let table_opt table tissue variable =
  Hashtbl.find_opt table (tissue, variable)

let table_get table tissue variable =
  match table_opt table tissue variable with
  | Some x -> x
  | None ->
      invalid_arg
        (Printf.sprintf "Organ: tissue data has no %S for tissue %S" variable
           tissue)

(** Convert httk's fractions into this module's [tissue] record. Water is
    interstitial plus cellular water; lipids are cellular only. *)
let tissue_of_table table ~csv_name ~name ~clearance =
  let get = table_get table csv_name in
  let fcell =
    match table_opt table csv_name "Fcell" with
    | Some x -> x
    | None -> 1. -. get "Fint"
  in
  let fint = 1. -. fcell in
  let cell_lipid = fcell *. get "FLc" in
  let neutral_lipid_fraction = cell_lipid *. get "Fn_Lc" in
  let neutral_phospholipid_fraction = cell_lipid *. get "Fn_PLc" in
  {
    name;
    lipid_mass_percent =
      100. *. (neutral_lipid_fraction +. neutral_phospholipid_fraction);
    water_fraction = fint +. (fcell *. get "FWc");
    lipids = { neutral_lipid_fraction; neutral_phospholipid_fraction };
    lipoprotein_ratio = default_lipoprotein_ratio;
    clearance;
  }

(** Organ multiplier: organ volume = httk fraction (L/kg) * body weight. *)
let organ_volume_l table ~csv_name ~weight_kg =
  table_get table csv_name "Vol (L/kg)" *. weight_kg

(** Blood volume (L) by Nadler's equation. Height in m, weight in kg. Sex "X"
    averages the two equations. *)
let blood_volume_nadler ~sex ~height_m ~weight_kg =
  let h3 = height_m ** 3. in
  let male = (0.3669 *. h3) +. (0.03219 *. weight_kg) +. 0.6041 in
  let female = (0.3561 *. h3) +. (0.03308 *. weight_kg) +. 0.1833 in
  match String.uppercase_ascii sex with
  | "M" -> male
  | "F" -> female
  | "X" -> (male +. female) /. 2.
  | _ -> invalid_arg "Organ: sex must be M, F, or X"

(** Blood flow = cardiac output = heart rate * stroke volume, in L/h. Stroke
    volumes are rough resting averages. *)
let compute_blood_flow_l_per_h ~sex ~heart_rate_bpm =
  let stroke_volume_l =
    match String.uppercase_ascii sex with
    | "M" -> 0.070
    | "F" -> 0.060
    | "X" -> 0.065
    | _ -> invalid_arg "Organ: sex must be M, F, or X"
  in
  heart_rate_bpm *. stroke_volume_l *. 60.

(** Build the patient configuration the engine needs.
    [plasma_unbound_fraction] is drug specific (default 1.0 = no plasma
    binding). [tissue_data_path] is the CSV from step 2. *)
let configure_patient ?(plasma_unbound_fraction = 1.0)
    ?(plasma_lipids = default_plasma_lipids) ?(species = "Human")
    ~tissue_data_path ~smiles ~weight_kg ~height_m ~sex ~heart_rate_bpm () =
  check_positive "weight" weight_kg;
  check_positive "height" height_m;
  check_positive "heart rate" heart_rate_bpm;
  let log_p = log_p_of_smiles smiles in
  let drug = { log_p; plasma_unbound_fraction } in
  let predict = partition_predictor plasma_lipids drug in
  let table = load_tissue_table ~species tissue_data_path in
  let build name csv_name clearance =
    let tissue = tissue_of_table table ~csv_name ~name ~clearance in
    let volume_l = organ_volume_l table ~csv_name ~weight_kg in
    check_positive "tissue volume in liters" volume_l;
    {
      tissue;
      volume_l;
      connections = [ Blood ];
      partition_coefficient = predict tissue;
    }
  in
  let blood_volume_l = blood_volume_nadler ~sex ~height_m ~weight_kg in
  let blood_flow = compute_blood_flow_l_per_h ~sex ~heart_rate_bpm in
  check_positive "blood volume in liters" blood_volume_l;
  check_positive "blood flow" blood_flow;
  {
    blood_volume_l;
    blood_flow_l_per_h = blood_flow;
    organs_info =
      [|
        build "liver" "liver" Hepatic;
        build "kidneys" "kidney" Renal;
        build "remaining tissues" "rest" No_clearance;
      |];
  }

(** O(1) lookup of an organ's info; [None] for Blood. *)
let organ_of patient = function
  | Blood -> None
  | Liver -> Some patient.organs_info.(0)
  | Kidneys -> Some patient.organs_info.(1)
  | Remaining_tissues -> Some patient.organs_info.(2)

let blood_volume_l patient = patient.blood_volume_l
let blood_flow_l_per_h patient = patient.blood_flow_l_per_h
let organs_info patient = patient.organs_info

let tissue organ = organ.tissue
let volume_l organ = organ.volume_l
let connections organ = organ.connections
let partition_coefficient organ = organ.partition_coefficient
let compartment_order = [ Blood; Liver; Kidneys; Remaining_tissues ]
