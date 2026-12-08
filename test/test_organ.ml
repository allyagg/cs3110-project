(** Had some old tests here, but as Julia and I reorganized / compartmentalized
    organ's structure to include separate patient and drug ml/mli files, a new
    testing suite was hence required to ensure the capabilities across these
    three files align and behave as they should *)

(** AI was used to aid in test generation, however each test's behavior was
    manually traced by me to make sure the expedcted and actual behavior align.
    This is in accordance to our team's AI usage policy. *)

(** Though drug and patient were extracted from organ, this test file tests all
    three as they work in close correspondance and any error here would reveal
    errors within patient and drug individually *)

open OUnit2
open Cs3110_project

let assert_float expected actual =
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 1e-9)
    ~printer:(Printf.sprintf "%.12g") expected actual

let assert_invalid_arg f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> assert_failure "Expected Invalid_argument"

let no_lipids : Organ.lipids =
  { neutral_lipid_fraction = 0.; neutral_phospholipid_fraction = 0. }

let liver_tissue : Organ.tissue =
  {
    name = "liver";
    lipid_mass_percent = 15.;
    water_fraction = 0.6;
    lipids =
      { neutral_lipid_fraction = 0.1; neutral_phospholipid_fraction = 0.05 };
    lipoprotein_ratio = 0.5;
    clearance = Organ.Hepatic;
  }

let with_tissue_csv contents f =
  let path = Filename.temp_file "tissue_test" ".csv" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
      let output = open_out path in
      Fun.protect
        ~finally:(fun () -> close_out output)
        (fun () -> output_string output contents);
      f path)

(* Reorder the columns to check that the parser looks them up by name. With zero
   tissue lipids and fu = 1, each Kp equals its water fraction. *)
let tissue_csv =
  "Water Fraction,Tissue,Volume Basis,neutral lipid composition,phospholipid \
   composition,Lipoprotein Ratio\n\
   0.70,Liver,0.025,0,0,0\n\
   0.80,Kidney,0.004,0,0,0\n\
   0.60,Rest,0.85,0,0,0\n"

let organ_tests =
  "Organ"
  >::: [
         ( "create stores values and defaults to a blood connection" >:: fun _ ->
           let organ =
             Organ.create ~tissue:liver_tissue ~volume_l:1.75
               ~partition_coefficient:2. ()
           in
           assert_equal liver_tissue (Organ.tissue organ);
           assert_float 1.75 (Organ.volume_l organ);
           assert_float 2. (Organ.partition_coefficient organ);
           assert_equal [ Organ.Blood ] (Organ.connections organ) );
         ( "create rejects a zero volume" >:: fun _ ->
           assert_invalid_arg (fun () ->
               Organ.create ~tissue:liver_tissue ~volume_l:0.
                 ~partition_coefficient:2. ()) );
         ( "create rejects tissue fractions that sum above one" >:: fun _ ->
           let tissue = { liver_tissue with water_fraction = 0.95 } in
           assert_invalid_arg (fun () ->
               Organ.create ~tissue ~volume_l:1.75 ~partition_coefficient:2. ())
         );
         ( "CSV supplies composition and weight-scaled volume" >:: fun _ ->
           with_tissue_csv tissue_csv (fun path ->
               let table = Organ.load_tissue_table path in
               let tissue =
                 Organ.tissue_of_table table ~csv_name:"liver"
                   ~name:"Test liver" ~clearance:Organ.Hepatic
               in
               assert_equal ~printer:Fun.id "Test liver" tissue.name;
               assert_equal Organ.Hepatic tissue.clearance;
               assert_float 0.7 tissue.water_fraction;
               assert_float 1.75
                 (Organ.organ_volume_l table ~csv_name:"liver" ~weight_kg:70.))
         );
         ( "CSV rejects a missing required column" >:: fun _ ->
           with_tissue_csv "Tissue,Water Fraction\nliver,0.70\n" (fun path ->
               assert_invalid_arg (fun () -> Organ.load_tissue_table path)) );
         ( "CSV rejects an empty file" >:: fun _ ->
           with_tissue_csv "" (fun path ->
               assert_invalid_arg (fun () -> Organ.load_tissue_table path)) );
         ( "CSV rejects a non-numeric value" >:: fun _ ->
           with_tissue_csv
             "Tissue,Neutral Lipid Composition,Phospholipid Composition,Water \
              Fraction,Volume Basis,Lipoprotein Ratio\n\
              liver,abc,0,0.70,0.025,0\n"
             (fun path ->
               assert_invalid_arg (fun () -> Organ.load_tissue_table path)) );
         ( "tissue_of_table rejects a tissue with no row" >:: fun _ ->
           with_tissue_csv tissue_csv (fun path ->
               let table = Organ.load_tissue_table path in
               assert_invalid_arg (fun () ->
                   Organ.tissue_of_table table ~csv_name:"spleen" ~name:"Spleen"
                     ~clearance:Organ.No_clearance)) );
         ( "create rejects a blank tissue name" >:: fun _ ->
           assert_invalid_arg (fun () ->
               Organ.create ~tissue:{ liver_tissue with name = "   " }
                 ~volume_l:1.75 ~partition_coefficient:2. ()) );
         ( "partition predictor rejects a NaN lipid fraction" >:: fun _ ->
           let lipids : Organ.lipids =
             { neutral_lipid_fraction = nan; neutral_phospholipid_fraction = 0. }
           in
           let drug : Drug.neutral_drug =
             { log_p = 1.; plasma_unbound_fraction = 1. }
           in
           assert_invalid_arg (fun () ->
               Organ.partition_predictor lipids drug liver_tissue) );
         ( "partition predictor rejects a lipid fraction above one" >:: fun _ ->
           let lipids : Organ.lipids =
             { neutral_lipid_fraction = 1.5; neutral_phospholipid_fraction = 0. }
           in
           let drug : Drug.neutral_drug =
             { log_p = 1.; plasma_unbound_fraction = 1. }
           in
           assert_invalid_arg (fun () ->
               Organ.partition_predictor lipids drug liver_tissue) );
         ( "predict_partition_coefficients keeps input order" >:: fun _ ->
           let drug : Drug.neutral_drug =
             { log_p = 1.; plasma_unbound_fraction = 1. }
           in
           let other = { liver_tissue with name = "kidney" } in
           let predicted =
             Organ.predict_partition_coefficients no_lipids drug
               [ liver_tissue; other ]
           in
           assert_equal ~printer:(String.concat ",") [ "liver"; "kidney" ]
             (List.map fst predicted);
           assert_float 1.785 (List.assoc "liver" predicted);
           assert_float
             (Organ.partition_predictor no_lipids drug other)
             (List.assoc "kidney" predicted) );
       ]

let drug_tests =
  "Drug"
  >::: [
         ( "logP is converted using base 10" >:: fun _ ->
           let drug : Drug.neutral_drug =
             { log_p = 1.; plasma_unbound_fraction = 1. }
           in
           (* P = 10, so Kp = 0.6 + 10*0.1 + (0.3*10 + 0.7)*0.05. *)
           assert_float 1.785
             (Organ.partition_predictor no_lipids drug liver_tissue) );
         ( "plasma binding affects the partition coefficient" >:: fun _ ->
           let drug : Drug.neutral_drug =
             { log_p = 1.; plasma_unbound_fraction = 0.5 }
           in
           (* Binding term = (1/0.5 - 1)*0.5, so Kp = 0.5*(1.785 + 0.5). *)
           assert_float 1.1425
             (Organ.partition_predictor no_lipids drug liver_tissue) );
         ( "invalid unbound fractions are rejected" >:: fun _ ->
           List.iter
             (fun fraction ->
               let drug : Drug.neutral_drug =
                 { log_p = 1.; plasma_unbound_fraction = fraction }
               in
               assert_invalid_arg (fun () ->
                   Organ.partition_predictor no_lipids drug liver_tissue))
             [ 0.; -0.1; 1.01; nan ] );
         ( "nonfinite logP is rejected" >:: fun _ ->
           let drug : Drug.neutral_drug =
             { log_p = infinity; plasma_unbound_fraction = 1. }
           in
           assert_invalid_arg (fun () ->
               Organ.partition_predictor no_lipids drug liver_tissue) );
       ]

let patient_tests =
  "Patient"
  >::: [
         ( "Nadler blood volume for M, F, and X" >:: fun _ ->
           let volume sex =
             Patient.blood_volume_nadler ~sex ~height_m:1.8 ~weight_kg:70.
           in
           assert_float 4.9971608 (volume "M");
           assert_float 4.5756752 (volume "F");
           assert_float 4.786418 (volume "X") );
         ( "cardiac output for M, F, and X in liters per hour" >:: fun _ ->
           let flow sex =
             Patient.compute_blood_flow_l_per_h ~sex ~heart_rate_bpm:60.
           in
           assert_float 252. (flow "M");
           assert_float 216. (flow "F");
           assert_float 234. (flow "X") );
         ( "volume and cardiac output reject an unknown sex" >:: fun _ ->
           assert_invalid_arg (fun () ->
               Patient.blood_volume_nadler ~sex:"Q" ~height_m:1.8 ~weight_kg:70.);
           assert_invalid_arg (fun () ->
               Patient.compute_blood_flow_l_per_h ~sex:"Q" ~heart_rate_bpm:60.)
         );
         ( "Cockcroft-Gault renal clearance for M, F, and X in L/h" >:: fun _ ->
           (* (140 - 40) * 70 / 72 mL/min = 97.22 mL/min = 5.8333 L/h *)
           let renal sex =
             Patient.renal_clearance_l_per_h ~sex ~age_years:40. ~weight_kg:70.
           in
           assert_float (7000. /. 72. *. 0.06) (renal "M");
           assert_float (7000. /. 72. *. 0.06 *. 0.85) (renal "f");
           assert_float (7000. /. 72. *. 0.06 *. 0.925) (renal "X") );
         ( "renal clearance falls with age and is zero from age 140" >:: fun _ ->
           let renal age_years =
             Patient.renal_clearance_l_per_h ~sex:"M" ~age_years ~weight_kg:70.
           in
           assert_bool "older patient clears less" (renal 80. < renal 30.);
           assert_float 0. (renal 140.);
           assert_float 0. (renal 150.) );
         ( "renal clearance rejects bad inputs" >:: fun _ ->
           assert_invalid_arg (fun () ->
               Patient.renal_clearance_l_per_h ~sex:"Q" ~age_years:40.
                 ~weight_kg:70.);
           assert_invalid_arg (fun () ->
               Patient.renal_clearance_l_per_h ~sex:"M" ~age_years:0.
                 ~weight_kg:70.);
           assert_invalid_arg (fun () ->
               Patient.renal_clearance_l_per_h ~sex:"M" ~age_years:40.
                 ~weight_kg:Float.nan) );
         ( "hepatic clearance scales liver blood flow by weight" >:: fun _ ->
           assert_float 90. (Patient.hepatic_clearance_l_per_h ~weight_kg:70.);
           assert_float 45. (Patient.hepatic_clearance_l_per_h ~weight_kg:35.);
           assert_invalid_arg (fun () ->
               Patient.hepatic_clearance_l_per_h ~weight_kg:0.) );
         ( "configure rejects a zero heart rate" >:: fun _ ->
           with_tissue_csv tissue_csv (fun tissue_data_path ->
               assert_invalid_arg (fun () ->
                   Patient.configure ~tissue_data_path ~smiles:"CCO"
                     ~weight_kg:70. ~height_m:1.8 ~sex:"M" ~heart_rate_bpm:0. ()))
         );
         ( "configure rejects blank SMILES" >:: fun _ ->
           with_tissue_csv tissue_csv (fun tissue_data_path ->
               assert_invalid_arg (fun () ->
                   Patient.configure ~tissue_data_path ~smiles:" "
                     ~weight_kg:70. ~height_m:1.8 ~sex:"M" ~heart_rate_bpm:60.
                     ())) );
         ( "configure rejects an invalid SMILES" >:: fun _ ->
           with_tissue_csv tissue_csv (fun tissue_data_path ->
               assert_invalid_arg (fun () ->
                   Patient.configure ~tissue_data_path ~smiles:"C1CC"
                     ~weight_kg:70. ~height_m:1.8 ~sex:"M" ~heart_rate_bpm:60.
                     ())) );
         ( "configure assigns volumes and Kp values to the right organs"
         >:: fun _ ->
           let rdkit_status =
             Sys.command
               "python3 -c 'from rdkit import Chem; from rdkit.Chem import \
                Crippen' > /dev/null 2>&1"
           in
           skip_if (rdkit_status <> 0) "This integration test requires RDKit";
           with_tissue_csv tissue_csv (fun tissue_data_path ->
               let patient =
                 Patient.configure ~tissue_data_path ~smiles:"CCO"
                   ~weight_kg:70. ~height_m:1.8 ~sex:"M" ~heart_rate_bpm:60. ()
               in
               assert_float 4.9971608 (Patient.blood_volume_l patient);
               assert_float 252. (Patient.blood_flow_l_per_h patient);
               let names =
                 Patient.organs patient
                 |> Array.map (fun organ -> (Organ.tissue organ).name)
                 |> Array.to_list
               in
               assert_equal [ "liver"; "kidneys"; "remaining tissues" ] names;
               List.iter
                 (fun (compartment, volume, kp, clearance) ->
                   match Patient.organ_of patient compartment with
                   | None ->
                       assert_failure "Expected an organ for this compartment"
                   | Some organ ->
                       assert_float volume (Organ.volume_l organ);
                       assert_float kp (Organ.partition_coefficient organ);
                       assert_equal clearance (Organ.tissue organ).clearance)
                 [
                   (Organ.Liver, 1.75, 0.7, Organ.Hepatic);
                   (Organ.Kidneys, 0.28, 0.8, Organ.Renal);
                   (Organ.Remaining_tissues, 59.5, 0.6, Organ.No_clearance);
                 ];
               assert_equal None (Patient.organ_of patient Organ.Blood)) );
       ]

let () =
  run_test_tt_main
    ("Organ, Drug, and Patient" >::: [ organ_tests; drug_tests; patient_tests ])
