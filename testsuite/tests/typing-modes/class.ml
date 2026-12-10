(* TEST
    oxpect;
*)

(* This file tests that classes/objects are sound wrt modes. *)

let unique_use : 'a @ unique -> unit = fun _ -> ()

let portable_use : 'a @ portable -> unit = fun _ -> ()
[%%expect.type {|
val portable_use : 'a @ portable -> unit
|}]

(* There is a closure_lock of legacy around a class. We test for comonadic and
   monadic axes separately. *)

(* class cannot refer to external local things *)
let foo () =
    let s @ local = "hello" in
    let module M = struct
    class cla = object
        val k = s
    end
    end in ()
[%%expect.error {|
File "_", line 4, characters 16-17:
Error: The value s is local
       but is expected to be global
         because it is used in a class (at file "<phrase_2>", lines 3-5, characters 16-7).
|}]
[%%expect.type {|
|}]

(* class can refer to external unique things, but only as aliased. *)
let foo () =
    let (s @ unique) = "hello" in
    let module M = struct
    class cla = object
        val k = unique_use s
    end
    end in ()
[%%expect.error {|
File "_", line 4, characters 27-28:
Error: This value is aliased
         because it is used in a class (at file "<phrase_3>", lines 3-5, characters 16-7).
       However, the highlighted expression is expected to be unique.
|}]
[%%expect.type {|
|}]

(* instance variables need to be defined as legacy *)
class cla = object
    val x = ("world" : _ @ local)
end
[%%expect.error {|
File "_", line 1, characters 12-33:
Error: This value is local but is expected to be global.
|}]
[%%expect.type {|
|}]

(* instance variables are available as legacy to methods *)
class cla = object
    val x = (fun y -> y : _ @ portable)

    method foo = portable_use x
end
[%%expect.error {|
File "_", line 3, characters 30-31:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]

(* values written to instance variables need to be legacy *)
class cla = object
    val mutable x = "hello"

    method foo = x <- ("world" : _ @ local)
end
[%%expect.error {|
File "_", line 3, characters 22-43:
Error: This value is local but is expected to be global.
|}]
[%%expect.type {|
|}]

class cla = object
    method m = "hello"
end

class type cla = object
    method m : string
end

[%%expect.type {|
class type cla = object method m : string end
|}]

(* object crosses to [global] and [many]. Below, we only demonstrate [global]. *)

(* crosses at method dispatch *)
let foo (obj @ local) =
    obj#m
[%%expect.type {|
val foo : < m : 'a; .. > @ local -> 'a
|}]

(* crosses at function application *)
let foo (obj @ local) =
    ref (obj : cla)
[%%expect.type {|
val foo : cla @ local -> cla ref
|}]

(* crosses at binding site. This allows the closure to be global. *)
let foo (obj : cla @ local) =
    ref (fun () -> let _ = obj in ())
[%%expect.type {|
val foo : cla @ local -> (unit -> unit) ref
|}]

(* Objects don't cross monadic axes. Objects are defined at [uncontended]
    always, but that doesn't mean they cross contention. *)
let foo (obj : cla @ contended) =
    let _ @ uncontended = obj in
    ()
[%%expect.error {|
File "_", line 1, characters 26-29:
Error: This value is contended but is expected to be uncontended.
|}]
[%%expect.type {|
|}]

(* methods are available as legacy *)
let u =
    let obj = new cla in
    portable_use obj#m
[%%expect.warn {|
File "_", line 1, characters 8-11:
Warning 26 [unused-var]: unused variable obj.
|}]
[%%expect.error {|
File "_", line 2, characters 17-22:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]

(* for methods, arguments can be of any modes *)
class cla = object
    method foo (x : unit -> unit) = portable_use x
end
[%%expect.type {|
class cla : object method foo : (unit -> unit) @ portable -> unit end
|}]

(* the argument mode is soundly required during application *)
let foo () =
    let x @ nonportable = fun x -> x in
    let o = new cla in
    o#foo x
[%%expect.error {|
File "_", line 3, characters 10-11:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]


(* Closing over classes affects closure's mode *)
let u =
    let foo () = new cla in
    portable_use foo
[%%expect.error {|
File "_", line 2, characters 17-20:
Error: This value is nonportable
         because it closes over the class cla at file "<phrase_16>", line 1, characters 21-24
         which is nonportable because classes are always at the legacy modes.
       However, the highlighted expression is expected to be portable.
|}]
[%%expect.type {|
|}]

module type SC = sig
    class cla : object end
end
[%%expect.type {|
module type SC = sig class cla : object  end end
|}]

let u =
    let foo () =
        let m = (module struct class cla = object end end : SC) in
        let module M = (val m) in
        new M.cla
    in
    portable_use foo
[%%expect.type {|
val u : unit
|}]

(* objects are always legacy *)
let u =
    let obj = new cla in
    portable_use obj
[%%expect.error {|
File "_", line 2, characters 17-20:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]

let foo () =
    let x = object end in
    portable_use x
[%%expect.error {|
File "_", line 2, characters 17-18:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]

class cla = object
    method m =
        let o = {< >} in
        portable_use o
end
[%%expect.error {|
File "_", line 3, characters 21-22:
Error: This value is nonportable but is expected to be portable.
|}]
[%%expect.type {|
|}]
