(* TEST
    oxpect;
*)

let portable_use : _ @ portable -> unit = fun _ -> ()

let ( let* ) o f =
  match o with
  | None -> None
  | Some x -> f x

let ( and* ) a b =
  match a, b with
  | Some a, Some b -> Some (a, b)
  | _ -> None

[%%expect.type {|
val ( and* ) : 'a option -> 'b option -> ('a * 'b) option
|}]

(* bindings are required to be legacy *)
let foo () =
    let* a = ("hello" : @ local) in
    ()
[%%expect.error {|
File "_", line 1, characters 13-32:
Error: This value is local but is expected to be global.
|}]
[%%expect.type {|
|}]

let foo () =
    let* a = Some "hello"
    and* b = ("hello" : @ local) in
    ()
[%%expect.error {|
File "_", line 2, characters 13-32:
Error: This value is local but is expected to be global.
|}]
[%%expect.type {|
|}]

(* Bindings are avialable as legacy *)
let foo () =
    let* a = Some (fun x -> x)
    and* b = Some (fun x -> x) in
    portable_use a
[%%expect.error {|
File "_", line 3, characters 17-18:
Error: This value is nonportable
         because it is an element of the tuple at file "<phrase_5>", line 1, characters 4-8
         which is nonportable.
       However, the highlighted expression is expected to be portable.
|}]
[%%expect.type {|
|}]

let foo () =
    let* a = Some (fun x -> x)
    and* b = Some (fun x -> x) in
    portable_use b
[%%expect.error {|
File "_", line 3, characters 17-18:
Error: This value is nonportable
         because it is an element of the tuple at file "<phrase_6>", line 1, characters 4-8
         which is nonportable.
       However, the highlighted expression is expected to be portable.
|}]
[%%expect.type {|
|}]

(* Body required to be legacy *)
let foo () =
    let _ =
        let* a = Some (fun x -> x) in
        ("hello" : @ local)
    in
    ()
[%%expect.error {|
File "_", line 3, characters 8-27:
Error: This value is local but is expected to be global.
|}]
[%%expect.type {|
|}]

(* The whole letop is available as legacy *)
let foo () =
    portable_use (
        let* a = Some (fun x -> x) in
        fun x -> x
    )
[%%expect.error {|
File "_", lines 1-4, characters 17-5:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]
