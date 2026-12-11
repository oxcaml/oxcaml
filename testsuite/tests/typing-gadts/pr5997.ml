(* TEST
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


type (_, _) comp =
  | Eq : ('a, 'a) comp
  | Diff : ('a, 'b) comp
;;

module U = struct type t = T end;;

module M : sig
  type t = T
  val comp : (U.t, t) comp
end = struct
  include U
  let comp = Eq
end;;

catch @@ fun () -> match M.comp with | Diff -> false;;
[%%expect.warn {|
Line 16, characters 19-52:
16 | catch @@ fun () -> match M.comp with | Diff -> false;;
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Eq"
|}]
[%%expect.output {|
Exception: File "", line 16, characters 19-24: Pattern matching failed.
|}]
[%%expect.type {|
type (_, _) comp = Eq : ('a, 'a) comp | Diff : ('a, 'b) comp
module U : sig type t = T end
module M : sig type t = T val comp : (U.t, t) comp end
- : bool option
|}];;

module U = struct type t = {x : int} end;;

module M : sig
  type t = {x : int}
  val comp : (U.t, t) comp
end = struct
  include U
  let comp = Eq
end;;

catch @@ fun () -> match M.comp with | Diff -> false;;
[%%expect.output {|
Exception: File "", line 11, characters 19-24: Pattern matching failed.
|}]
[%%expect.warn {|
Line 11, characters 19-52:
11 | catch @@ fun () -> match M.comp with | Diff -> false;;
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Eq"
|}]
[%%expect.type {|
module U : sig type t = { x : int; } end
module M : sig type t = { x : int; } val comp : (U.t, t) comp end
- : bool option
|}];;
