(* TEST
 expect;
*)

(* Package types are not checked: a first-class module may have a large
   package type. *)
module type Type = sig module type T end
let x : (module Type) = (module struct module type T = sig end end)
[%%expect{|
module type Type = sig module type T end
val x : (module Type) = <module>
|}]

(* Package coercion goes through signature inclusion, so it cannot
   instantiate an abstract module type with a large one. *)
module type Has_type = sig module type T end
module type Has_large = sig module type T = sig module type A end end
let coerce (p : (module Has_large)) = (p :> (module Has_type))
[%%expect{|
module type Has_type = sig module type T end
module type Has_large = sig module type T = sig module type A end end
val coerce : (module Has_large) -> (module Has_type) = <fun>
|}]
