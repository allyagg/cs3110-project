(** Native entry point: launch the GUI, then build and run the model on each
    submitted configuration. Run from the project root ([dune exec bin/main.exe])
    so the data paths below resolve. *)

open Cs3110_project

let tissue_data_path =
  Option.value (Sys.getenv_opt "PBPK_TISSUE_DATA") ~default:"data/tissue_data.csv"

let output_path = "data/time_series_data.csv"

(* ------------------------------------------------------------------ *)
(* Model: patient (Organ) -> rate matrix (Dynamics) + initial State    *)
(* ------------------------------------------------------------------ *)

(* Placeholders -- please verify. Fractions of cardiac output; the remaining
   tissues get the rest. *)
let liver_flow_fraction = 0.25
let kidney_flow_fraction = 0.19

let compartment_name = function
  | Organ.Blood -> "blood"
  | Organ.Liver -> "liver"
  | Organ.Kidneys -> "kidneys"
  | Organ.Remaining_tissues -> "remaining_tissues"

(** [build_model ~hepatic_cl ~renal_cl ~dose_mg patient] is
    [(dynamics, initial_state, max_step_h)] for the four-compartment model in
    {!Organ.compartment_order}. Each organ is perfusion limited and exchanges
    drug with blood only. With organ blood flow [q] (L/h), organ volume [v] (L),
    partition coefficient [kp], and blood volume [vb]:
    - blood to organ: [q /. vb]
    - organ to blood: [q /. (v *. kp)]
    - elimination from an organ with clearance [cl] (L/h): [cl /. (v *. kp)]

    The whole dose starts in blood. [max_step_h] is the largest Euler step that
    keeps every amount non-negative: 1 over the fastest rate at which drug
    leaves any compartment. *)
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
  let blood_volume = Organ.blood_volume_l patient in
  let cardiac_output = Organ.blood_flow_l_per_h patient in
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
  let n = List.length order in
  let out_rate = Array.make n 0. in
  let dynamics =
    List.fold_left
      (fun d c ->
        match Organ.organ_of patient c with
        | None -> d
        | Some organ ->
            let i = index c in
            let q = flow_fraction c *. cardiac_output in
            let v_kp =
              Organ.volume_l organ *. Organ.partition_coefficient organ
            in
            let to_organ = q /. blood_volume in
            let to_blood = q /. v_kp in
            let elim = clearance organ /. v_kp in
            out_rate.(blood) <- out_rate.(blood) +. to_organ;
            out_rate.(i) <- out_rate.(i) +. to_blood +. elim;
            d
            |> Dynamics.add_transfer ~from_:blood ~to_:i to_organ
            |> Dynamics.add_transfer ~from_:i ~to_:blood to_blood
            |> Dynamics.add_elimination i elim)
      (Dynamics.create n) order
  in
  let volume c =
    match Organ.organ_of patient c with
    | None -> blood_volume
    | Some organ -> Organ.volume_l organ
  in
  let initial =
    State.create
      ~names:(List.map compartment_name order)
      ~volumes:(List.map volume order)
      (List.map (fun c -> if c = Organ.Blood then dose_mg else 0.) order)
  in
  let fastest = Array.fold_left max 0. out_rate in
  (dynamics, initial, if fastest > 0. then 1. /. fastest else Float.infinity)

(** Runs {!Engine.run} and wraps each point as a {!State.t}. Eliminated drug is
    the dose minus what is still in the body, which is exact because transfers
    conserve mass. *)
let run_model ~duration_h ~step_h (dynamics, initial, max_step_h) =
  if step_h > max_step_h then
    invalid_arg
      (Printf.sprintf
         "Time step is too large for a stable Euler step with this patient. \
          Use %.3g h or less."
         max_step_h);
  let dose = State.total_in_body initial in
  Engine.run dynamics (State.amounts initial) duration_h step_h
  |> List.map (fun (time, amounts) ->
         let in_body = Array.fold_left ( +. ) 0. amounts in
         State.update ~time ~eliminated:(max 0. (dose -. in_body)) amounts
           initial)
  |> Data.of_states

(* ------------------------------------------------------------------ *)
(* Coordination: GUI config -> Organ -> model -> Engine -> Data        *)
(* ------------------------------------------------------------------ *)

let simulate (config : Gui_to_backend.t) =
  let patient =
    Organ.configure_patient ~tissue_data_path ~smiles:config.drug_SMILES
      ~weight_kg:config.patient_weight_kg ~height_m:config.patient_height_m
      ~sex:config.patient_sex ~heart_rate_bpm:config.patient_heart_rate_bpm ()
  in
  let series =
    build_model ~hepatic_cl:config.hepatic_clearance_l_per_h
      ~renal_cl:config.renal_clearance_l_per_h ~dose_mg:config.dose_mg patient
    |> run_model ~duration_h:config.duration_h ~step_h:config.step_h
  in
  Data.save_csv output_path series;
  series

let on_submit config =
  Printf.printf "\nReceived experiment configuration:\n%s\n%!"
    (Gui_to_backend.summary config);
  match simulate config with
  | series ->
      Printf.printf "Saved %d time points to %s\n%!" (Data.length series)
        output_path;
      Ok (Data.to_csv series)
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
