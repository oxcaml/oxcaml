(* The program of max_domains.ml that loads the plugins given to it, and
   prints the message of Dynlink for one that it refuses. *)

let () =
  Array.iteri
    (fun i plugin ->
      if i > 0
      then
        match Dynlink.loadfile plugin with
        | () -> Printf.printf "  %s: loaded\n" plugin
        | exception Dynlink.Error error ->
          Printf.printf "  %s\n" (Dynlink.error_message error))
    Sys.argv
