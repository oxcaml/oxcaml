let () =
  Printf.printf "%d\n"
    (Startup_apply.apply (Sys.opaque_identity Startup_apply.sum))
