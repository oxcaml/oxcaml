(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-scannable/non_pointer.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Checking non_pointer annotations, based on [typing-layouts-or-null/separability.ml]
   and [typing-jkind-bounds/annots.ml]. Since separability is now a scannable axis,
   these different files are actually testing very similar code paths. *)

(* Annotation on type parameters: *)
type t_maybeptr : any maybe_separable
[%%expect.warn {|
File "_", line 1, characters 22-37:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind any.
|}]
[%%expect.type {|
type t_maybeptr : any
|}]
type t_nonptr : any non_pointer
[%%expect.type {|
type t_nonptr : any non_pointer
|}]

type t_maybeptr_val : value_maybe_separable
[%%expect.type {|
type t_maybeptr_val : value_maybe_separable
|}]
type t_nonptr_val : value non_pointer
[%%expect.type {|
type t_nonptr_val : value non_pointer
|}]

type ('a : any maybe_separable) accepts_maybeptr
[%%expect.warn {|
File "_", line 1, characters 15-30:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind any.
|}]
[%%expect.type {|
type ('a : any) accepts_maybeptr
|}]
type ('a : any non_pointer) accepts_nonptr
[%%expect.type {|
type ('a : any non_pointer) accepts_nonptr
|}]

type ('a : value non_pointer64) accepts_nonptr64_val
[%%expect.type {|
type ('a : value non_pointer64) accepts_nonptr64_val
|}]

type succeeds = t_nonptr_val accepts_nonptr64_val
[%%expect.type {|
type succeeds = t_nonptr_val accepts_nonptr64_val
|}]
type succeeds = t_nonptr64_val accepts_nonptr64_val
[%%expect.error {|
File "_", line 1, characters 16-30:
Error: Unbound type constructor t_nonptr64_val
Hint:              Did you mean t_nonptr_val?
|}]

type fails = t_maybeptr_val accepts_nonptr64_val
[%%expect.error {|
File "_", line 1, characters 13-27:
Error: This type t_maybeptr_val should be an instance of type
         ('a : value non_pointer64)
       The layout of t_maybeptr_val is value_maybe_separable
         because of the definition of t_maybeptr_val at file "<phrase_2>", line 1, characters 0-43.
       But the layout of t_maybeptr_val must be a sublayout of 
           value non_pointer64
         because of the definition of accepts_nonptr64_val at file "<phrase_6>", line 1, characters 0-52.
       Note: The layout of immediate64 is value non_pointer64.
|}]

type succeeds = #(t_nonptr * t_maybeptr) accepts_maybeptr
[%%expect.type {|
type succeeds = #(t_nonptr * t_maybeptr) accepts_maybeptr
|}]
type succeeds = #(t_nonptr * t_maybeptr) accepts_nonptr
[%%expect.type {|
type succeeds = #(t_nonptr * t_maybeptr) accepts_nonptr
|}]
type succeeds = #(t_nonptr_val * t_nonptr) accepts_nonptr
[%%expect.type {|
type succeeds = #(t_nonptr_val * t_nonptr) accepts_nonptr
|}]
type succeeds = #(t_maybeptr_val * t_maybeptr) accepts_nonptr
[%%expect.type {|
type succeeds = #(t_maybeptr_val * t_maybeptr) accepts_nonptr
|}]

module M : sig
  type t : immediate64
end = struct
  type t : value mod everything non_pointer64
end
[%%expect.type {|
module M : sig type t : immediate64 end
|}]

type non_pointer  : value mod non_pointer maybe_separable
[%%expect.type {|
type non_pointer : value non_pointer
|}]
type check = non_pointer require_non_pointer
[%%expect.error {|
File "_", line 1, characters 25-44:
Error: Unbound type constructor require_non_pointer
|}]
