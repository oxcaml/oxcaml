(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-fstclassmod/scope_escape.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Typing for recursive modules checks scope escape *)
module type S = sig
  type t
end
[%%expect.type {|
module type S = sig type t end
|}];;

let rec (module M : S) =
  (module struct
    type t = M.t
  end : S
    with type t = M.t)
in
()
[%%expect.warn {|
File "_", line 1, characters 16-17:
Warning 26 [unused-var]: unused variable M.
|}]
[%%expect.error {|
File "_", lines 1-4, characters 2-22:
Error: This expression has type (module S with type t = M.t)
       but an expression was expected of type (module S)
|}];;
;;

let rec k =
  let (module K : S with type t = A.t) = k in
  (module struct
    type t = K.t
  end : S
    with type t = K.t)
and (module A : S) =
  (module struct
    type t = unit

    let x = ()
  end)
in
()
[%%expect.warn {|
File "_", line 1, characters 8-9:
Warning 26 [unused-var]: unused variable k.
|}]
[%%expect.error {|
File "_", lines 1-5, characters 2-22:
Error: This expression has type (module S with type t = A.t)
       but an expression was expected of type 'a
       The type constructor A.t would escape its scope
|}];;
;;
