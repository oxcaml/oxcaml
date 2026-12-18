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

let optional_last ~(y @ local) ?(x = 0) = length y + x [@@warning "-16"]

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

type sink = { write : acc @ local -> string @ local -> unit }

let sink = { write = add }

let labeled ~(a @ local) ~b =
  a.sum <- a.sum + b;
  fun ~c -> b + c

module Layout_poly = struct
  let poly_ f (type a) (_ : a -> a) (s @ local) n = length s + n
end

module Zero = struct
  let[@zero_alloc] no_alloc (_ @ local) = succ

  let[@zero_alloc] len (s @ local) = length s
end

let wide (acc @ local)
    x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20
    x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38
    x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56
    x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68 x69 x70 x71 x72 x73 x74
    x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87 x88 x89 x90 x91 x92
    x93 x94 x95 x96 x97 x98 x99 x100 x101 x102 x103 x104 x105 x106 x107 x108
    x109 x110 x111 x112 x113 x114 x115 x116 x117 x118 x119 x120 x121 x122
    x123 x124 x125 x126 x127 x128 =
  let total =
    x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 +
    x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 + x23 + x24 + x25 + x26 +
    x27 + x28 + x29 + x30 + x31 + x32 + x33 + x34 + x35 + x36 + x37 + x38 +
    x39 + x40 + x41 + x42 + x43 + x44 + x45 + x46 + x47 + x48 + x49 + x50 +
    x51 + x52 + x53 + x54 + x55 + x56 + x57 + x58 + x59 + x60 + x61 + x62 +
    x63 + x64 + x65 + x66 + x67 + x68 + x69 + x70 + x71 + x72 + x73 + x74 +
    x75 + x76 + x77 + x78 + x79 + x80 + x81 + x82 + x83 + x84 + x85 + x86 +
    x87 + x88 + x89 + x90 + x91 + x92 + x93 + x94 + x95 + x96 + x97 + x98 +
    x99 + x100 + x101 + x102 + x103 + x104 + x105 + x106 + x107 + x108 + x109 +
    x110 + x111 + x112 + x113 + x114 + x115 + x116 + x117 + x118 + x119 +
    x120 + x121 + x122 + x123 + x124 + x125 + x126 + x127 + x128
  in
  acc.sum <- acc.sum + total;
  total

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
