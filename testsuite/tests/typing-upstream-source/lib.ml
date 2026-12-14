external length : string @ local -> int = "%string_length"

external atomic_add : int Atomic.t @ local -> int -> unit = "%atomic_add"

type acc = { mutable sum : int }

let create () = { sum = 0 }

let sum acc = acc.sum

let add (acc @ local) (s @ local) = acc.sum <- acc.sum + length s

let add_sub (acc @ local) (s @ local) pos len =
  acc.sum <- acc.sum + length s + pos + len

let protect ~(finally @ local once) (f @ local once) =
  let result = f () in
  finally ();
  result

let find ?(from = 0) (s @ local) c = from + length s + Char.code c

let old (s @ local) n = length s + n

let calls = ref 0

let staged (_ @ local) =
  incr calls;
  let calls = !calls in
  fun () -> calls

let register (_ @ portable) = ()

let returns_local (s @ local) = exclave_ s

let returns_function n = (fun m -> n + m : int -> int)

type callback = string @ local -> int -> int

let callback (s @ local) n = length s + n

let unboxed (s @ local) (_ : float#) = length s

let here ~(here : [%call_pos]) (s @ local) n =
  length s + n + here.pos_lnum

let polymorphic (id : 'a. 'a -> 'a) (s @ local) n = id (length s) + id n

module Sub = struct
  type t = int

  let make (s @ local) n = length s + n

  let get t = t
end

module Make (X : sig end) = struct
  module Sub = Sub

  let get = Sub.get
end

module type Output = sig
  val output : acc @ local -> string -> unit
end

module type Abstract = sig
  type ('a : any) t
end

module type Phantom = sig
  type ('a : float64) t = int
end

module type Alias = sig
  type ('a : any) t = 'a list

  val f : float# t -> int
end
