(* TEST
 expect;
*)

module M1 : sig
  val f : ('a : bits64). 'a -> 'a
end = struct
  let f x = ignore x; x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f x = ignore x; x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         sig val f : ('a : bits64). 'a -> 'a end
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val f : ('a : bits64). 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is bits64
         because of the definition of f at line 2, characters 2-33.
       But the layout of 'a must be a value layout
         because of the definition of f at line 4, characters 8-23.
|}]

module M2 : sig
  val g : ('b : bits64). 'a -> 'b -> 'a
end = struct
  let g x y = ignore y; x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let g x y = ignore y; x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val g : 'a -> 'b -> 'a end
       is not included in
         sig val g : 'a ('b : bits64). 'a -> 'b -> 'a end
       Values do not match:
         val g : 'a -> 'b -> 'a
       is not included in
         val g : 'a ('b : bits64). 'a -> 'b -> 'a
       The type "'a -> 'b -> 'a" is not compatible with the type "'a -> 'c -> 'a"
       The layout of 'a is bits64
         because of the definition of g at line 2, characters 2-39.
       But the layout of 'a must be a value layout
         because of the definition of g at line 4, characters 8-25.
|}]

let make_pair () : _ * (_ : bits64) = assert false
let take_pair (_ : _ * (_ : immediate)) = ()
let () = take_pair (make_pair ())
[%%expect{|
val make_pair : ('a : any) ('b : bits64). unit -> 'a * 'b = <fun>
val take_pair : ('a : any) ('b : immediate). 'a * 'b -> unit = <fun>
Line 3, characters 19-33:
3 | let () = take_pair (make_pair ())
                       ^^^^^^^^^^^^^^
Error: This expression has type "'a * 'b"
       but an expression was expected of type "'a * 'c"
       The layout of 'a is value non_pointer
         because of the definition of take_pair at line 2, characters 14-44.
       But the layout of 'a must overlap with bits64
         because of the definition of make_pair at line 1, characters 14-50.
       Note: The layout of immediate is value non_pointer.
|}]
