(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/pr7668_bad.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M : sig
  type t = [
    | `A of int
    | `B of [ `BA | `BB of unit list ]
    | `C of unit ]

  val a : t -> t
end = struct
  type t = [
    | `A of int
    | `B of [ `BA | `BB of unit list ]
    | `C of unit ]

let a b =
  let f = function
    | Ok x -> x
    | Error _ -> `C ()
  in
  f (match b with
      | `A pc ->
        begin match pc with
          | 1 -> Ok (`B `BA)
          | _ -> Ok (`B (`BB [1;2;3]))
        end
      | _ -> assert false)

end
[%%expect.error {|
File "_", lines 7-26, characters 6-3:
Error: Signature mismatch:
       ...
       Values do not match:
         val a :
           [> `A of int ] ->
           [> `B of [> `BA | `BB of int list ] | `C of unit ]
       is not included in
         val a : t -> t
       The type
         [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ] ->
         [> `B of [> `BA | `BB of int list ] | `C of unit ]
       is not compatible with the type t -> t
       Type [> `B of [> `BA | `BB of int list ] | `C of unit ]
       is not compatible with type
         t = [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ]
       Types for tag `BB are incompatible
       File "<phrase_0>", line 6, characters 2-16: Expected declaration
       File "<phrase_0>", line 13, characters 4-5: Actual declaration
|}]
;;

