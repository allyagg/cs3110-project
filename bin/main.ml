(** Native entry point: launch the GUI and receive validated model inputs. *)
let main () =
  let assets =
    Filename.concat (Filename.dirname Sys.executable_name) "../public"
  in
  Gui_server.run ~assets ~on_submit:(fun config ->
      Printf.printf "\nReceived experiment configuration:\n%s\n%!"
        (Gui_to_backend.summary config))

let () =
  Sys.catch_break true;
  try main () with Sys.Break -> print_endline "\nPBPK interface stopped."
