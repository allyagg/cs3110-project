(** Native entry point: launch the GUI, then build and run the model on each
    submitted configuration. Run from the project root
    ([dune exec bin/main.exe]) so the data paths below resolve. *)

open Cs3110_project

let tissue_data_path =
  Option.value
    (Sys.getenv_opt "PBPK_TISSUE_DATA")
    ~default:"data/tissue_data.csv"

let output_path = "data/time_series_data.csv"
let plot_path = "data/concentration_plot.svg"

(* ------------------------------------------------------------------ *)
(* Experiment configuration. Create Patient.t that will be an input for
the rate matrix described in Dynamics. Create the initial State      
with a dosed blood compartment (as if intravenous infusion*)
(* ------------------------------------------------------------------ *)

(* Cardiac output Hyper parameters from *)
let liver_flow_fraction = 0.25
let kidney_flow_fraction = 0.22

(* establish quick calling for the compartment's name *)
let compartment_name = function
  | Organ.Blood -> "blood"
  | Organ.Liver -> "liver"
  | Organ.Kidneys -> "kidneys"
  | Organ.Remaining_tissues -> "remaining_tissues"

(** [build_model ~hepatic_cl ~renal_cl ~dose_mg patient] turns a {!Patient.t}
    into [(dynamics, initial_state)] for the four-compartment model in
    {!Organ.compartment_order}. Each organ is perfusion limited and exchanges
    drug with blood only as per !Dynamics.add_perfusion; organs with hepatic or
    renal clearance also eliminate drug ({!Dynamics.add_clearance}). The whole
    dose starts in blood. *)

let build_model ~hepatic_cl ~renal_cl ~dose_mg patient =
  let order = Organ.compartment_order in
  let index c =
    let rec find i = function
      | [] -> invalid_arg "Model: compartment missing from order"
      | x :: rest -> if x = c then i else find (i + 1) rest
    in
    find 0 order
  in
  let blood = index Organ.Blood in
  let blood_volume = Patient.blood_volume_l patient in
  let cardiac_output = Patient.blood_flow_l_per_h patient in
  let flow_fraction = function
    | Organ.Blood -> 0.
    | Organ.Liver -> liver_flow_fraction
    | Organ.Kidneys -> kidney_flow_fraction
    | Organ.Remaining_tissues ->
        1. -. liver_flow_fraction -. kidney_flow_fraction
  in
  let clearance organ =
    match (Organ.tissue organ).clearance with
    | Organ.No_clearance -> 0.
    | Organ.Hepatic -> hepatic_cl
    | Organ.Renal -> renal_cl
  in
  let dynamics =
    List.fold_left
      (fun d c ->
        match Patient.organ_of patient c with
        | None -> d
        | Some organ ->
            let i = index c in
            let organ_volume = Organ.volume_l organ in
            let kp = Organ.partition_coefficient organ in
            d
            |> Dynamics.add_perfusion ~blood ~organ:i
                 ~flow:(flow_fraction c *. cardiac_output)
                 ~blood_volume ~organ_volume ~kp
            |> Dynamics.add_clearance ~organ:i ~clearance:(clearance organ)
                 ~organ_volume ~kp)
      (Dynamics.create (List.length order))
      order
  in
  let volume c =
    match Patient.organ_of patient c with
    | None -> blood_volume
    | Some organ -> Organ.volume_l organ
  in
  let initial =
    State.create
      ~names:(List.map compartment_name order)
      ~volumes:(List.map volume order)
      (List.map (fun c -> if c = Organ.Blood then dose_mg else 0.) order)
  in
  (dynamics, initial)

(** Runs the model with {!Engine.run_states}. Raises [Invalid_argument] if
    [step_h] is larger than {!Dynamics.max_stable_step}, since a larger Euler
    step would drive some amounts negative. *)
let run_model ~duration_h ~step_h (dynamics, initial) =
  let max_step_h = Dynamics.max_stable_step dynamics in
  if step_h > max_step_h then
    invalid_arg
      (Printf.sprintf
         "Time step is too large for a stable simulation with this patient and \
          drug. Use %.3g h or less."
         max_step_h);
  Engine.run_states dynamics initial duration_h step_h |> Data.of_states

(* ------------------------------------------------------------------ *)
(* Coordination: GUI config -> Patient -> model -> Engine -> Data      *)
(* ------------------------------------------------------------------ *)

(** [model_notes ~log_p ~hepatic_cl ~renal_cl patient] describes the values the
    model computed rather than read from the form, for the GUI summary. *)
let model_notes ~log_p ~hepatic_cl ~renal_cl patient =
  let kp c =
    match Patient.organ_of patient c with
    | Some organ -> Printf.sprintf "%.3g" (Organ.partition_coefficient organ)
    | None -> "-"
  in
  let charge_note =
    "Assumes the drug is uncharged at body pH (6 to 8) and not bound to plasma \
     proteins."
  in
  Printf.sprintf
    "Calculated by the model:\n\
     Drug logP (RDKit Crippen): %.2f\n\
     Tissue:plasma Kp: liver %s, kidneys %s, remaining tissues %s\n\
     Estimated hepatic clearance: %.3g L/h (assumes extraction ratio 1)\n\
     Estimated renal clearance: %.3g L/h (Cockcroft-Gault)\n\
     %s"
    log_p (kp Organ.Liver) (kp Organ.Kidneys)
    (kp Organ.Remaining_tissues)
    hepatic_cl renal_cl charge_note

let simulate (config : Gui_to_backend.t) =
  let log_p = Patient.log_p_of_smiles config.drug_SMILES in
  let patient =
    Patient.configure ~tissue_data_path ~smiles:config.drug_SMILES
      ~weight_kg:config.patient_weight_kg ~height_m:config.patient_height_m
      ~sex:config.patient_sex ~heart_rate_bpm:config.patient_heart_rate_bpm ()
  in
  let hepatic_cl =
    Patient.hepatic_clearance_l_per_h ~weight_kg:config.patient_weight_kg
  in
  let renal_cl =
    Patient.renal_clearance_l_per_h ~sex:config.patient_sex
      ~age_years:config.patient_age_years ~weight_kg:config.patient_weight_kg
  in
  let series =
    build_model ~hepatic_cl ~renal_cl ~dose_mg:config.dose_mg patient
    |> run_model ~duration_h:config.duration_h ~step_h:config.step_h
  in
  Data.save_csv output_path series;
  Plot.save_svg plot_path series;
  (series, model_notes ~log_p ~hepatic_cl ~renal_cl patient)

let on_submit config =
  Printf.printf "\nReceived experiment configuration:\n%s\n%!"
    (Gui_to_backend.summary config);
  match simulate config with
  | series, notes ->
      Printf.printf "%s\nSaved %d time points to %s and plot to %s\n%!" notes
        (Data.length series) output_path plot_path;
      (* The browser splits the results on "\n---\n": CSV, then the chart. *)
      Ok (notes, Data.to_csv series ^ "\n---\n" ^ Plot.to_svg series)
  | exception Invalid_argument message -> Error message
  | exception Sys_error message -> Error ("File error: " ^ message)
  | exception Csv.Failure (row, col, message) ->
      Error
        (Printf.sprintf "%s: row %d, column %d: %s" tissue_data_path row col
           message)

let main () =
  let assets =
    Filename.concat (Filename.dirname Sys.executable_name) "../public"
  in
  Gui_server.run ~assets ~on_submit

let () =
  Sys.catch_break true;
  try main () with Sys.Break -> print_endline "\nPBPK interface stopped."
