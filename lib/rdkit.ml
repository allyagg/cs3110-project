let log_p ~python ~script ~smiles =
  let smiles = String.trim smiles in
  if smiles = "" || String.contains smiles '\000' then
    Error "Invalid drug SMILES"
  else
    try
      let channel =
        Unix.open_process_args_in python [| python; script; smiles |]
      in
      match In_channel.input_all channel with
      | exception exn ->
          ignore (Unix.close_process_in channel);
          raise exn
      | output -> (
          match Unix.close_process_in channel with
          | Unix.WEXITED 0 -> (
              match float_of_string_opt (String.trim output) with
              | Some value when Float.is_finite value -> Ok value
              | _ -> Error "RDKit returned an invalid logP value")
          | Unix.WEXITED 10 -> Error "Invalid drug SMILES"
          | _ -> Error "RDKit failed to calculate logP")
    with Unix.Unix_error _ | Sys_error _ -> Error "Could not run RDKit"
