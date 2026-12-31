(* TEST
   flags = " -typing-recovery";
   ocamlc_byte_exit_status = "2";
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
*)

module Deep : sig
  val x : bool * int
end = struct
  let x = (false, "")
end

let _ : int = snd Deep.x + 1

module Poly : sig
  val f : int -> float
end = struct
  let f x = x
end

let _ : float = Poly.f 1 +. 2.

module Shadow = struct
  module type s
  type t = A
  module M : sig val f : (module s) -> t -> t end = struct
    module type s
    type t = B
    let f (module X : s) A = B
  end
  let g (x : (module s)) : t = M.f x A
end

module Shadow_hidden = struct
  module type a
  type a = A
  module M : sig val f : a -> (module a) -> a end = struct
    type a = B
    let f A _ = B
  end
  let g x : a = M.f A x
end

type t = [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ]

module Variants : sig
  val a : t -> t
end = struct
  let a = function
    | `A 1 -> `B `BA
    | _ -> `B (`BB [1; 2; 3])
end

let _ : t = Variants.a (`C ())

class c = object method m = 0 end

module Objects : sig
  val f : #c -> #c
end = struct
  let f (x : #c) = x
end

let _ : int = (Objects.f (new c))#m

module Recursive : sig
  val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'bar > as 'bar) > -> unit
end = struct
  let f (x : < m : 'a. 'a * ('a * 'foo) > as 'foo) = ()
end

let _ = Recursive.f

module Modes : sig
  val f : 'a @ read -> 'b @ write -> 'a * 'b @ read
end = struct
  let f a b = (a, b)
end

let _ = Modes.f 1 2

let r = ref None

module Writer : sig
  val write : [< `A of string | `B of int ] -> unit
end = struct
  let write x = match x with `A _ | `B _ -> r := Some x
end

let () = Writer.write (`A "a")
let () = r := Some (`B 1)

let weak : ('a : value) list ref = ref []

module Jkind : sig
  val f : float# list -> unit
end = struct
  let f x = weak := x
end

let () = weak := ["s"]

let pair = List.hd [fun (_ : int * 'a) -> ()]

module Tuple : sig
  val f : string * float -> unit
end = struct
  let f = pair
end

let () = Tuple.f ("", 0.)
let () = pair (1, object method m = [ `A ] end)

let spine = ref []
let hidden = ref None

module Shared : sig
  val f : 'a option -> int -> unit
end = struct
  let f l h = spine := l; hidden := Some h
end

let () = hidden := Some !spine
let () = spine := [object method m = !hidden end]

let x : int = "not an int"
