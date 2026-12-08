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
          "Could not read that SMILES code, so logP could not be calculated. \
           Check it for typos, or click Try This on an example drug. If no \
           SMILES works, python3 with RDKit may not be installed (see \
           INSTALL.md).";
      let ic = open_in out in
      let line =
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> input_line ic)
      in
      match float_of_string_opt (String.trim line) with
      | Some v when Float.is_finite v -> v
      | _ -> invalid_arg "Organ: unreadable logP output from RDKit")

