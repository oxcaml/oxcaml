let a = unbound_value

let b = Unbound_module.x

let c = Env_errors_renamed.x

let d = also_unbound

type _ g = Int : int g | Bool : bool g

let e : int g * int g -> unit = function Int, Int -> ()
