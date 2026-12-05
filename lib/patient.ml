type patient_body = {
  blood : b;
  liver : t;
  kidneys : t;
  remaining_tissues : t;
}

let estimate_blood_volume_l ~weight_kg compartment =
  check_positive "weight in kilograms" weight_kg;
  volume = 0.0771 *. weight_kg;
  volume

(** Estimates total cardiac output in lph *)
let estimate_cardiac_output_lph ~weight_kg ~height_cm ~bpm =
  check_positive "weight in kg" weight_kg;
  check_positive "height in cm" height_cm;
  check_positive "heart rate in bpm" bpm;
  let body_surface_area = sqrt (height_cm *. weight_kg /. 3600.) in
  let stroke_volume_ml = 40. *. body_surface_area in
  let output = stroke_volume_ml *. bpm *. 60. /. 1000. in
  check_positive "cardiac output" output;
  output


let partition_coefficient organ = organ.partition_coefficient

let predict_partition_coefficients plasma_lipids drug organs =
  let predict = Organ.partition_predictor plasma_lipids drug in
  List.map (fun tissue -> (tissue.name, predict tissue)) organs



let create_patient plasma_lipids drug ~weight_kg ~height_cm ~bpm
    ~liver ~kidneys ~remaining_tissues =
    
  let cardiac_output = estimate_cardiac_output_lph ~weight_kg ~height_cm ~bpm in
  let predict = partition_predictor plasma_lipids drug in
  


  
    let volume_l = estimate_volume_l ~weight_kg compartment in
    let tissue = { tissue with volume_l } in
    {
      tissue;
      blood_flow_lph = flow_fraction *. cardiac_output;
      connections = [ Blood ];
      partition_coefficient = predict tissue;
    }




