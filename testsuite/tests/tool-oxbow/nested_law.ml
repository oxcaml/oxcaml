external (=) : int -> int -> bool = "%equal"

let f x b =
  if x = 42
  then
    let module _ =
      struct
        law_ x_is_42 : b implies_ x = 42
      end
    in
    ()
