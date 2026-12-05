(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/private_methods_in_self.ml, an expect test. *)

(* While an immediate object is being typed, its private methods are fields of
   its self type. Unifying self with a closed object type that doesn't list a
   private method removes the method from the self type; listing it makes it
   public (warning 15). *)

let o = object (self) method private p = 1
  method q = let _ = [self; (assert false : < q : unit >)] in () end
[%%expect.type {|
val o : < q : unit >
|}]


let o = object (self) method private p = 1
  method q = let _ = [(assert false : < q : unit >); self] in () end
[%%expect.type {|
val o : < q : unit >
|}]


let o = object (self) method private p = 1
  method q = let _ = [self; (assert false : < p : int; q : unit >)] in () end
[%%expect.warn {|
File "_", line 1, characters 8-77:
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: p.
|}]
[%%expect.type {|
val o : < p : int; q : unit >
|}]


let o = object (self) method private p = 1
  method q = let _ = [(assert false : < p : int; q : unit >); self] in () end
[%%expect.warn {|
File "_", line 1, characters 8-77:
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: p.
|}]
[%%expect.type {|
val o : < p : int; q : unit >
|}]


(* The same holds when self is included in a signature that lists the private
   method. *)

let o = object (self) method private p = 1
  method q = let module M : sig val x : < p : int; q : int > end =
    struct let x = self end in 1 end
[%%expect.warn {|
File "_", lines 1-2, characters 8-36:
Warning 15 [implicit-public-methods]: the following private methods were made
  public implicitly: p.
|}]
[%%expect.type {|
val o : < p : int; q : int >
|}]

