(* TEST
   flags = " -typing-recovery -extension runtime_metaprogramming \
            -extension layout_poly_alpha -syntax-quotations";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/frozen_error_types.ml. *)

(* With typing recovery, the type checker reports every error and carries
   on after undoing the unifications done while typing the erroneous code.
   Each error keeps a copy of the types it mentions, so that it is reported
   with the types as they were when it was found. One error of each kind
   that mentions types: *)

(* CR-someday: in the list of errors, the messages for [g ~y:10], [o#n] and
   [<[int]> expr] lack a line break, before their last line or at their
   end. *)

(* Label_mismatch *)
type a = { x : int; y : int }
type b = { x : int; z : string }
let _ = { x = 1; y = 2; z = "oops" }

(* Pattern_type_clash *)
let f (x : int) = match x with "a" -> ()

(* Or_pattern_type_clash *)
let _ = match (1, "hello") with (x, _) | (_, x) -> x

(* Expr_type_clash *)
let _ : int = "hello"

(* Apply_non_function *)
let _ = 1 2

(* Apply_wrong_label *)
let g ~x = x + 1
let _ = g ~y:10

(* Wrong_name *)
let _ = fun (r : a) -> r.height

(* Undefined_method *)
let _ = fun (o : < m : int >) -> o#n

(* Private_type *)
type p = private A
let _ = A

(* Private_label *)
type q = private { mutable foo : int }
let _ = fun (r : q) -> r.foo <- 1

(* Not_subtype *)
let _ = fun x -> (x : < m : int > :> < m : int; n : int >)

(* Coercion_failure *)
let _ = ([`B] :> [`A] list)

(* Too_many_arguments *)
let _ : _ -> int = fun x y -> 0

(* Abstract_wrong_label *)
let (_ : x:int -> int) = fun y -> y

(* Less_general *)
let poly (id : 'a. 'a -> 'a) = id 3
let _ = poly (fun x -> x + 1)

(* Not_a_packed_module *)
let _ = 1 + (module struct end)

(* An error that mentions no types. *)
let _ = function Some x, Some x -> x

(* Errors that mention types of every form. *)
module type S = sig type t end
class c = object method m = 1 end
let _ : (int * int) * (#(int * int) -> unit) * < m : 'a. 'a -> 'a >
        * (module S with type t = int) = 1
let _ = fun (o : #c) -> (o : int)
let _ : int box = 1
let _ : <[int]> expr = 1
let f (x : 'a eval) : 'a = x
let h : (repr_ 'a). 'a -> int = 1
