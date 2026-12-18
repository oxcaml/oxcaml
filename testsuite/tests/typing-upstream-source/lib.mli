(* A library that uses modes and kinds. The tests of this directory use it
   from files of the universe [no_extensions]. *)

(* A sum of string lengths. *)
type acc

val create : unit -> acc

val sum : acc -> int

val add : acc @ local -> string @ local -> unit

val add_sub : acc @ local -> string @ local -> int -> int -> unit

val protect :
  finally:(unit -> unit) @ local once -> (unit -> 'a) @ local once -> 'a

val find : ?from:int -> string @ local -> char -> int

val old : string @ local -> int -> int [@@deprecated "use [find]"]

external length : string @ local -> int = "%string_length"

external atomic_add : int Atomic.t @ local -> int -> unit = "%atomic_add"

(* The first argument is counted: this function is not [fun s n -> ..]. *)
val staged : string @ local -> unit -> int

val register : (unit -> unit) @ portable -> unit

val returns_local : string @ local -> string @ local

val returns_function : int -> (int -> int) @ portable

type callback = string @ local -> int -> int

val callback : callback

val unboxed : string @ local -> float# -> int

val here : here:[%call_pos] -> string @ local -> int -> int

val polymorphic : ('a. 'a -> 'a) -> string @ local -> int -> int

(* A function in a record is not an identifier. *)
type sink = { write : acc @ local -> string @ local -> unit }

val sink : sink

val labeled : a:acc @ local -> b:int -> (c:int -> int)

module Layout_poly : sig
  val poly_ f : ('a -> 'a) -> string @ local -> int -> int
end

module Zero : sig
  val no_alloc : string @ local -> int -> int [@@zero_alloc arity 1]

  val len : string @ local -> int [@@zero_alloc]
end

(* 129 parameters, more than a function takes in native code. *)
val wide :
  acc @ local ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int -> int -> int ->
  int -> int -> int -> int -> int -> int -> int -> int ->
  int

module Sub : sig
  type t

  val make : string @ local -> int -> t

  val get : t -> int
end

module Make (X : sig end) : sig
  module Sub : sig
    type t

    val make : string @ local -> int -> t
  end

  val get : Sub.t -> int
end

module type Output = sig
  val output : acc @ local -> string -> unit
end

module type Adder = sig
  val add : acc @ local -> string @ local -> unit

  val atomic_add : int Atomic.t @ local -> int -> unit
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

val optional_last : y:string @ local -> ?x:int -> int
