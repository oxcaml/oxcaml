(* TEST
 flags = "-upstream-source";
 expect;
*)

(* [include] exports values at the types of their eta-expansions. *)

module B : sig
  type t = Buffer.t
  val create : int -> t
  val add_string : t -> string -> unit
  val add_substring : t -> string -> int -> int -> unit
end = struct
  include Buffer
end
[%%expect{|
module B :
  sig
    type t = Buffer.t
    val create : int -> t
    val add_string : t -> string -> unit
    val add_substring : t -> string -> int -> int -> unit
  end
|}]

(* So does [module type of]. *)

module L : sig end = struct
  module type S = module type of List

  module M : S = struct
    include List
    let mem x l = List.exists (fun y -> x = y) l
  end
end
[%%expect{|
module L : sig end
|}]

(* Submodules are included in turn. *)

module R : sig
  module State : sig
    type t = Random.State.t
    val int : t -> int -> int
  end
end = struct
  include Random
end
[%%expect{|
Lines 6-8, characters 6-3:
6 | ......struct
7 |   include Random
8 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val init : int -> unit
           val full_init : int array -> unit
           val self_init : unit -> unit
           val bits : unit -> int
           val int : int -> int
           val full_int : int -> int
           val int_in_range : min:int -> max:int -> int
           val int32 : Int32.t -> Int32.t
           val int32_in_range : min:int32 -> max:int32 -> int32
           val nativeint : Nativeint.t -> Nativeint.t
           val nativeint_in_range :
             min:nativeint -> max:nativeint -> nativeint
           val int64 : Int64.t -> Int64.t
           val int64_in_range : min:int64 -> max:int64 -> int64
           val float : float -> float
           val bool : unit -> bool
           val bits32 : unit -> Int32.t
           ...
         end
       is not included in
         sig
           module State :
             sig type t = Random.State.t val int : t -> int -> int end
         end
       In module "State":
       Modules do not match:
         sig
           type t = Random.State.t
           val make : int array -> t @@ portable
           val make_self_init : unit -> t @@ portable
           val copy : t @ local -> t @@ portable
           val bits : t @ local -> int @@ portable
           val int : t @ local -> int -> int @@ portable
           val full_int : t @ local -> int -> int @@ portable
           val int_in_range : t @ local -> min:int -> max:int -> int @@
             portable
           val int32 : t @ local -> Int32.t -> Int32.t @@ portable
           val int32_in_range : t @ local -> min:int32 -> max:int32 -> int32
             @@ portable
           val nativeint : t @ local -> Nativeint.t -> Nativeint.t @@
             portable
           val nativeint_in_range :
             t @ local -> min:nativeint -> max:nativeint -> nativeint @@
             portable
           val int64 : t @ local -> Int64.t -> Int64.t @@ portable
           val int64_in_range : t @ local -> min:int64 -> max:int64 -> int64
             @@ portable
           val float : t @ local -> float -> float @@ portable
           val bool : t @ local -> bool @@ portable
           ...
         end
       is not included in
         sig type t = Random.State.t val int : t -> int -> int end
       In module "State":
       Values do not match:
         val int : t @ local -> int -> int @@ portable
       is not included in
         val int : t -> int -> int
       The type "t @ local -> int -> int" is not compatible with the type
         "t -> int -> int"
       The return mode was expected to be "global" but is "local"
       File "random.mli", line 201, characters 2-35: Actual declaration
|}]

(* A module is not coerced: there is no wrapper to make the types agree. *)

module A : sig
  val add_string : Buffer.t -> string -> unit
end = Buffer
[%%expect{|
Line 3, characters 6-12:
3 | end = Buffer
          ^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = Buffer.t
           val create : int -> t @@ portable
           val contents : t -> string @@ portable
           val to_bytes : t -> bytes @@ portable
           val sub : t -> int -> int -> string @@ portable
           val blit : t @ local -> int -> bytes @ local -> int -> int -> unit
             @@ portable
           val nth : t -> int -> char @@ portable
           val length : t -> int @@ portable
           val clear : t -> unit @@ portable
           val reset : t -> unit @@ portable
           val output_buffer : out_channel @ local -> t -> unit @@ portable
           val truncate : t -> int -> unit @@ portable
           val add_char : t -> char -> unit @@ portable
           val add_utf_8_uchar : t -> Uchar.t -> unit @@ portable
           val add_utf_16le_uchar : t -> Uchar.t -> unit @@ portable
           val add_utf_16be_uchar : t -> Uchar.t -> unit @@ portable
           ...
         end
       is not included in
         sig val add_string : Buffer.t -> string -> unit end
       Values do not match:
         val add_string : t @ local -> string @ local -> unit @@ portable
       is not included in
         val add_string : Buffer.t -> string -> unit
       The type "t @ local -> string @ local -> unit"
       is not compatible with the type "Buffer.t -> string -> unit"
       The return mode was expected to be "global" but is "local"
       File "buffer.mli", line 151, characters 0-52: Actual declaration
|}]

(* Nor is a primitive given a type that changes how it is curried. *)

module P : sig
  val add : int Atomic.t -> int -> unit
end = Atomic
[%%expect{|
Line 3, characters 6-12:
3 | end = Atomic
          ^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : value_or_null) t =
             'a Atomic.t = {
             mutable contents : 'a [@atomic];
           }
           external make : 'a -> ('a t [@local_opt]) @@ portable
             = "%makemutable"
           external make_contended : 'a -> ('a t [@local_opt]) @@ portable
             = "caml_atomic_make_contended"
           external get : 'a t @ local -> 'a @@ portable = "%atomic_load"
           external set : ('a t [@local_opt]) -> 'a -> unit @@ portable
             = "%atomic_set"
           external exchange : ('a t [@local_opt]) -> 'a -> 'a @@ portable
             = "%atomic_exchange"
           external compare_and_set : ('a t [@local_opt]) -> 'a -> 'a -> bool
             @@ portable = "%atomic_cas"
           external compare_exchange : ('a t [@local_opt]) -> 'a -> 'a -> 'a
             @@ portable = "%atomic_compare_exchange"
           external fetch_and_add : int t @ local -> int -> int @@ portable
             = "%atomic_fetch_add"
           external add : int t @ local -> int -> unit @@ portable
             = "%atomic_add"
           external sub : int t @ local -> int -> unit @@ portable
             = "%atomic_sub"
           external logand : int t @ local -> int -> unit @@ portable
             = "%atomic_land"
           external logor : int t @ local -> int -> unit @@ portable
             = "%atomic_lor"
           external logxor : int t @ local -> int -> unit @@ portable
             = "%atomic_lxor"
           val incr : int t @ local -> unit @@ portable
           val decr : int t @ local -> unit @@ portable
           ...
         end
       is not included in
         sig val add : int Atomic.t -> int -> unit end
       Values do not match:
         external add : int t @ local -> int -> unit @@ portable
           = "%atomic_add"
       is not included in
         val add : int Atomic.t -> int -> unit
       The type "int t @ local -> int -> unit" is not compatible with the type
         "int Atomic.t -> int -> unit"
       The return mode was expected to be "global" but is "local"
       File "atomic.mli", line 88, characters 0-60: Actual declaration
|}]
