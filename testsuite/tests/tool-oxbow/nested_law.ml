external (=) : int -> int -> bool = "%equal"

let f x =
  if x = 42
  then
    let module _ =
      struct
        law_ x_is_42 : x = 42
      end
    in
    ()
