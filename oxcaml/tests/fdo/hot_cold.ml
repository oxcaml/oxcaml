(* Compiled with a profile written by hand (hot_cold_profile.txt), which names
   the body hash of [f] and the index of its branch: update it when changing
   [f]'s body. *)

let[@inline never] hot () = print_string "hot"

let[@inline never] cold () = print_string "cold"

let[@inline never] f b = if b then hot () else cold ()

let () = f (Array.length Sys.argv > 1)
