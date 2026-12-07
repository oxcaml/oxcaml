(* TEST
    oxpect;
*)
[@@@oxpect.stop_after "lambda"]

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
val portable_use : 'a @ portable -> unit
val ( let* ) : 'a ('b : any). 'a option -> ('a -> 'b option) -> 'b option
val ( and* ) : 'a option -> 'b option -> ('a * 'b) option
|}]

(* bindings are required to be legacy *)
let foo () =
    let* a = ("hello" : @ local) in
    ()
[%%expect.error {|
Line 2, characters 13-32:
2 |     let* a = ("hello" : @ local) in
                 ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

let foo () =
    let* a = Some "hello"
    and* b = ("hello" : @ local) in
    ()
[%%expect.error {|
Line 3, characters 13-32:
3 |     and* b = ("hello" : @ local) in
                 ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* Bindings are avialable as legacy *)
let foo () =
    let* a = Some (fun x -> x)
    and* b = Some (fun x -> x) in
    portable_use a
[%%expect.error {|
Line 4, characters 17-18:
4 |     portable_use a
                     ^
Error: This value is "nonportable"
         because it is an element of the tuple at line 2, characters 4-8
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo () =
    let* a = Some (fun x -> x)
    and* b = Some (fun x -> x) in
    portable_use b
[%%expect.error {|
Line 4, characters 17-18:
4 |     portable_use b
                     ^
Error: This value is "nonportable"
         because it is an element of the tuple at line 2, characters 4-8
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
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
Line 4, characters 8-27:
4 |         ("hello" : @ local)
            ^^^^^^^^^^^^^^^^^^^
Error: This value is "local" but is expected to be "global".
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
Lines 2-5, characters 17-5:
2 | .................(
3 |         let* a = Some (fun x -> x) in
4 |         fun x -> x
5 |     )
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]
