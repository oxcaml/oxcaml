(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Boxed float32 *)

type t = float32;;
[%%expect.type {|
type t = float32
|}];;

let _ : float32 = 1.0s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 1.s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 1e10s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 1e+1s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 1e-1s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 0x111.000s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 0x1.4p+0s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 0xf.ffffffffffff8p+1020s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 0x8p-972s;;
[%%expect.type {|
- : float32
|}];;

let _ : float32 = 0xc.d5e6fp+1_24s;;
[%%expect.type {|
- : float32
|}];;

(* A (trivial) match with no float32 cases is allowed. *)
let () =
  match 0.0s with
  | _ -> ()
;;

let () =
  match 0.0s with
  | 0.0s -> ()
  | _ -> ()
;;

let () =
  match 0.0s with
  | 0.0s -> ()
  | 1.0s -> ()
  | _ -> ()
;;
[%%expect.error {|
Line 1:
Error: float32 literal patterns are not supported.
|}];;

let () =
  match 0.0s with
  | 0.0s -> ()
;;
[%%expect.error {|
Line 1:
Error: float32 literal patterns are not supported.
|}];;

(* Unboxed float32 *)

let ignore (f : float32_u) = ()
[%%expect.type {|
val ignore : float32_u -> unit
|}];;

type t = float32_u;;
[%%expect.type {|
type t = float32_u
|}];;

let () = ignore #1.0s;;;;

let () = ignore #1.s;;;;

let () = ignore #1e10s;;;;

let () = ignore #1e+1s;;;;

let () = ignore #1e-1s;;;;

let () = ignore #0x111.000s;;;;

let () = ignore #0x1.4p+0s;;;;

let () = ignore #0xf.ffffffffffff8p+1020s;;;;

let () = ignore #0x8p-972s;;;;

let () = ignore #0xc.d5e6fp+1_24s;;;;

(* A (trivial) match with no float32 cases is allowed. *)
let () =
  match #0.0s with
  | _ -> ()
;;

let () =
  match #0.0s with
  | #0.0s -> ()
  | _ -> ()
;;

let () =
  match #0.0s with
  | #0.0s -> ()
  | #1.0s -> ()
  | _ -> ()
;;
[%%expect.error {|
Line 1:
Error: float32 literal patterns are not supported.
|}];;

let () =
  match #0.0s with
  | #0.0s -> ()
;;
[%%expect.error {|
Line 1:
Error: float32 literal patterns are not supported.
|}];;

type t = char#;;
[%%expect.type {|
type t = char#
|}];;

type t = int8;;
[%%expect.type {|
type t = int8
|}];;

type t = int16;;
[%%expect.type {|
type t = int16
|}];;

let c () = #'a';;
[%%expect.type {|
val c : unit -> char#
|}]

let i8 = -1s;;
[%%expect.type {|
val i8 : int8
|}];;

let i16 = -1S;;
[%%expect.type {|
val i16 : int16
|}];;
