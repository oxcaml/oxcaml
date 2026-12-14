(* TEST
 flags = "-upstream-source";
 expect;
*)

(* Values whose types have non-legacy modes are used at the types of their
   eta-expansions. *)

let mem = List.memq
[%%expect{|
val mem : 'a -> 'a list -> bool = <fun>
|}]

let add = Buffer.add_string (Buffer.create 16)
[%%expect{|
val add : string -> unit = <fun>
|}]

let saved : (string -> unit) list ref = ref []
let () = saved := Buffer.add_string (Buffer.create 16) :: !saved
[%%expect{|
val saved : (string -> unit) list ref = {contents = []}
|}]

let apply (f : Buffer.t -> string -> unit) b = f b "x"
let () = apply Buffer.add_string (Buffer.create 16)
[%%expect{|
val apply : (Buffer.t -> string -> unit) -> Buffer.t -> unit = <fun>
|}]

let protect = Fun.protect
[%%expect{|
val protect : finally:(unit -> unit) -> (unit -> 'a) -> 'a = <fun>
|}]

let iter b l = List.iter (Buffer.add_string b) l
[%%expect{|
val iter : Buffer.t -> string list -> unit = <fun>
|}]

let piped b = "x" |> Buffer.add_string b
[%%expect{|
val piped : Buffer.t -> unit = <fun>
|}]

(* Full applications are not expanded. *)

let full b = Buffer.add_string b "x"
[%%expect{|
val full : Buffer.t -> unit = <fun>
|}]

(* A parameter that rejects legacy arguments keeps its mode. *)

let register = Printexc.Safe.register_printer
[%%expect{|
val register : (exn -> string option) @ portable -> unit = <fun>
|}]

let r = ref 0
let () = Printexc.Safe.register_printer (fun _ -> incr r; None)
[%%expect{|
val r : int ref = {contents = 0}
Line 2, characters 55-56:
2 | let () = Printexc.Safe.register_printer (fun _ -> incr r; None)
                                                           ^
Error: This value is "contended"
         because it is used inside the function at line 2, characters 40-63
         which is expected to be "portable".
       However, the highlighted expression is expected to be "uncontended".
|}]
