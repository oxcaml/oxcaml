(* TEST
   oxpect;
*)

(* Tests that the reported modes are the cause of a signature module mismatch, even
   when that mode is implied by another (e.g. local implies yielding). *)

module M : sig
  val with_ : f:('a -> 'a) @ local -> unit

end = struct
  let with_ ~f =
    let (use_f @ local unyielding) x =
      f x
    in
    let _ = use_f in
    ()
end
[%%expect.error {|
File "_", lines 3-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val with_ : f:('a -> 'b) @ local unyielding -> unit end
       is not included in
         sig val with_ : f:('a -> 'a) @ local -> unit end
       Values do not match:
         val with_ : f:('a -> 'b) @ local unyielding -> unit
       is not included in
         val with_ : f:('a -> 'a) @ local -> unit
       The type f:('a -> 'a) @ local unyielding -> unit
       is not compatible with the type f:('a -> 'a) @ local -> unit
       The argument mode was expected to be unyielding but is yielding
       File "<phrase_0>", line 1, characters 2-42: Expected declaration
       File "<phrase_0>", line 4, characters 6-11: Actual declaration
|}]
[%%expect.type {|
|}]

(* Putting an unyielding annotation in the signature fixes the inclusion error *)
module M : sig
  val with_ : f:('a -> 'a) @ local unyielding -> unit

end = struct
  let with_ ~f =
    let (use_f @ local unyielding) x =
      f x
    in
    let _ = use_f in
    ()
end
[%%expect.type {|
module M : sig val with_ : f:('a -> 'a) @ local unyielding -> unit end
|}]

module M : sig
  val with_ : ('a -> 'a) @ local -> unit

end = struct
  let with_ f =
    let (use_f @ local unyielding) x =
      f x
    in
    let _ = use_f in
    ()
end
[%%expect.error {|
File "_", lines 3-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val with_ : ('a -> 'b) @ local unyielding -> unit end
       is not included in
         sig val with_ : ('a -> 'a) @ local -> unit end
       Values do not match:
         val with_ : ('a -> 'b) @ local unyielding -> unit
       is not included in
         val with_ : ('a -> 'a) @ local -> unit
       The type ('a -> 'a) @ local unyielding -> unit
       is not compatible with the type ('a -> 'a) @ local -> unit
       The argument mode was expected to be unyielding but is yielding
       File "<phrase_2>", line 1, characters 2-40: Expected declaration
       File "<phrase_2>", line 4, characters 6-11: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  val local_ret : 'a @ local -> 'a @ local unyielding

end = struct
  let local_ret (x @ local) = exclave_ x
end
[%%expect.error {|
File "_", lines 3-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val local_ret : 'a @ local -> 'a @ local end
       is not included in
         sig val local_ret : 'a @ local -> 'a @ local unyielding end
       Values do not match:
         val local_ret : 'a @ local -> 'a @ local
       is not included in
         val local_ret : 'a @ local -> 'a @ local unyielding
       The type 'a @ local -> 'a @ local is not compatible with the type
         'a @ local -> 'a @ local unyielding
       The return mode was expected to be unyielding but is yielding
       File "<phrase_3>", line 1, characters 2-53: Expected declaration
       File "<phrase_3>", line 4, characters 6-15: Actual declaration
|}]
[%%expect.type {|
|}]
