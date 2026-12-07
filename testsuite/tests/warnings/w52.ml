(* TEST
 flags = "-w +A";
 oxpect;
*)

let () = try () with Invalid_argument "Any" -> ();;
[%%expect.warn {|
File "_", line 1, characters 38-43:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|

|}];;

let () = try () with Match_failure ("Any",_,_) -> ();;
[%%expect.warn {|
File "_", line 1, characters 35-46:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|

|}];;

let () = try () with Match_failure (_,0,_) -> ();;
[%%expect.warn {|
File "_", line 1, characters 35-42:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|

|}];;

type t =
  | Warn of string  [@ocaml.warn_on_literal_pattern]
  | Without_warning of string
  | Warn' of nativeint [@ocaml.warn_on_literal_pattern]
  | Deep of (string * int) list [@ocaml.warn_on_literal_pattern];;
[%%expect.type {|
type t =
    Warn of string
  | Without_warning of string
  | Warn' of nativeint
  | Deep of (string * int) list
|}];;

let f = function
| Warn "anything" -> ()
| Warn _ | Warn' _ | Without_warning _ | Deep _ -> ();;
[%%expect.warn {|
File "_", line 1, characters 7-17:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val f : t -> unit
|}];;

let g = function
| Warn' 0n -> ()
| Warn _ | Warn' _ | Without_warning _ | Deep _ -> ();;
[%%expect.warn {|
File "_", line 1, characters 8-10:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val g : t -> unit
|}];;

let h = function
| Without_warning "outside" -> ()
| Warn _ | Warn' _ | Without_warning _ | Deep _ -> ();;
[%%expect.type {|
val h : t -> unit
|}];;

let i = function
| Deep (_ :: _ :: _ :: _) -> ()
| Warn _ | Warn' _ | Without_warning _ | Deep _ -> ();;
[%%expect.type {|
val i : t -> unit
|}];;

let j = function
| Deep (_ :: _ :: ("deep",_) :: _) -> ()
| Warn _ | Warn' _ | Without_warning _ | Deep _ -> ();;
[%%expect.warn {|
File "_", line 1, characters 7-34:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val j : t -> unit
|}];;
