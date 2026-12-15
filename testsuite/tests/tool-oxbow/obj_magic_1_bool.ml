external magic : 'a -> 'b = "%obj_magic"

let one : int = 1
let obj_true : bool = proven_safe_ magic one
