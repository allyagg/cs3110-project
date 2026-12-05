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
(* Organ data: logP and the tissue table                              *)
(* ------------------------------------------------------------------ *)

(** Placeholder -- please verify. *)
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

(** Step 2: tissue_data.csv, one row per tissue with columns
    [Tissue, neutral lipid composition, phospholipid composition,
    water fraction, volume basis, lipoprotein ratio]. Lipid and water values are fractions of
    tissue volume (0 to 1); volume basis is L per kg body weight. Headers are
    matched ignoring case, spaces and underscores, so column order does not
    matter. If a tissue repeats, the first row wins. *)
type tissue_table = (string, float * float * float * float * float) Hashtbl.t

let normalize s =
  String.lowercase_ascii s |> String.to_seq
  |> Seq.filter (fun c -> c <> ' ' && c <> '_' && c <> '\t')
  |> String.of_seq

let load_tissue_table path : tissue_table =
  match Csv.load path with
  | [] -> invalid_arg "Organ: tissue data file is empty"
  | header :: rows ->
      let col names label =
        let rec find i = function
          | [] -> invalid_arg ("Organ: tissue data is missing column " ^ label)
          | h :: _ when List.mem (normalize h) names -> i
          | _ :: t -> find (i + 1) t
        in
        find 0 header
      in
      let ti = col [ "tissue" ] "Tissue" in
      let ni = col [ "neutrallipidcomposition" ] "neutral lipid composition" in
      let pi =
        col
          [ "phospholipidcomposition"; "phosopholipidcomposition" ]
          "phospholipid composition"
      in
      let wi = col [ "waterfraction" ] "water fraction" in
      let vi = col [ "volumebasis" ] "volume basis" in
      let li = col [ "lipoproteinratio" ] "lipoprotein ratio" in
      let table = Hashtbl.create 8 in
      List.iter
        (fun row ->
          if List.length row > List.fold_left max 0 [ ti; ni; pi; wi; vi; li ] then
            let get i = String.trim (List.nth row i) in
            let num i =
              match float_of_string_opt (get i) with
              | Some x -> x
              | None ->
                  invalid_arg
                    (Printf.sprintf "Organ: tissue data for %S has a bad number %S"
                       (get ti) (get i))
            in
            let key = String.lowercase_ascii (get ti) in
            if key <> "" && not (Hashtbl.mem table key) then
              Hashtbl.add table key (num ni, num pi, num wi, num vi, num li))
        rows;
      table

let table_row table tissue =
  match Hashtbl.find_opt table tissue with
  | Some r -> r
  | None ->
      invalid_arg (Printf.sprintf "Organ: tissue data has no row for %S" tissue)

(** Read one tissue's row into this module's [tissue] record. *)
let tissue_of_table table ~csv_name ~name ~clearance =
  let ( neutral_lipid_fraction,
        neutral_phospholipid_fraction,
        water_fraction,
        _,
        lipoprotein_ratio ) =
    table_row table csv_name
  in
  {
    name;
    lipid_mass_percent =
      100. *. (neutral_lipid_fraction +. neutral_phospholipid_fraction);
    water_fraction;
    lipids = { neutral_lipid_fraction; neutral_phospholipid_fraction };
    lipoprotein_ratio;
    clearance;
  }

(** Organ volume = volume basis (L/kg) * body weight. *)
let organ_volume_l table ~csv_name ~weight_kg =
  let _, _, _, volume_basis, _ = table_row table csv_name in
  volume_basis *. weight_kg

(** Build one organ compartment. *)
let create ?(connections = [ Blood ]) ~tissue ~volume_l ~partition_coefficient
    () =
  check_tissue tissue;
  check_positive "tissue volume in liters" volume_l;
  check_positive "partition coefficient" partition_coefficient;
  { tissue; volume_l; connections; partition_coefficient }

let tissue organ = organ.tissue
let volume_l organ = organ.volume_l
let connections organ = organ.connections
let partition_coefficient organ = organ.partition_coefficient
let compartment_order = [ Blood; Liver; Kidneys; Remaining_tissues ]
