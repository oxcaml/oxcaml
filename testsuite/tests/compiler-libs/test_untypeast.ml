(* TEST
 flags = "-I ${ocamlsrcdir}/typing -I ${ocamlsrcdir}/parsing -I ${ocamlsrcdir}/utils";
 include ocamlcommon;
 expect;
*)

let run s =
  let pe = Parse.expression (Lexing.from_string s) in
  let te = Typecore.type_expression (Lazy.force Env.initial) pe in
  let ute = Untypeast.untype_expression te in
  Format.printf "%a@." Pprintast.expression ute
;;

[%%expect{|
val run : string -> unit = <fun>
|}];;

let run_structure s =
  let structure = Parse.implementation (Lexing.from_string s) in
  let typed_structure, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) structure
  in
  let structure = Untypeast.untype_structure typed_structure in
  Format.printf "%a@." Pprintast.structure structure
;;

[%%expect{|
val run_structure : string -> unit = <fun>
|}];;

run {| match None with Some (Some _) -> () | _ -> () |};;

[%%expect{|
match None with | Some (Some _) -> () | _ -> ()
- : unit = ()
|}];;

run {| let open struct type t = { mutable x : int [@atomic] } end in
       let _ = fun (v : t) -> v.x in () |};;

[%%expect{|
let open struct type t = {
                  mutable x: int [@atomic ]} end in
  let _ = fun (v : t) -> v.x in ()
- : unit = ()
|}];;

(***********************************)
(* Untypeast/pprintast maintain the arity of a function. *)

(* 4-ary function *)
run {| fun x y z -> function w -> x y z w |};;

[%%expect{|
fun x y z -> function | w -> x y z w
- : unit = ()
|}];;

(* 3-ary function returning a 1-ary function *)
run {| fun x y z -> (function w -> x y z w) |};;

[%%expect{|
fun x y z -> (function | w -> x y z w)
- : unit = ()
|}];;

run {| match None with Some (Some _) -> () | _ -> () |};;

[%%expect{|
match None with | Some (Some _) -> () | _ -> ()
- : unit = ()
|}];;

(***********************************)
(* Untypeast/pprintast maintain the arity of a function. *)

(* 4-ary function *)
run {| fun x y z -> function w -> x y z w |};;

[%%expect{|
fun x y z -> function | w -> x y z w
- : unit = ()
|}];;

(* 3-ary function returning a 1-ary function *)
run {| fun x y z -> (function w -> x y z w) |};;

[%%expect{|
fun x y z -> (function | w -> x y z w)
- : unit = ()
|}];;

(***********************************)
(* Untypeast/pprintast correctly handle value binding type annotations. *)

run {| let foo : 'a. 'a -> 'a = fun x -> x in foo |}

[%%expect{|
let foo : ('a : value) . 'a -> 'a = fun x -> x in foo
- : unit = ()
|}];;

run {| let foo : type a . a -> a = fun x -> x in foo |}

[%%expect{|
let foo : ('a : value) . 'a -> 'a = fun (type a) -> (fun x -> x : a -> a) in
foo
- : unit = ()
|}];;

run {|
  let module MS = struct module type S = sig end end in
  (fun _ -> ())
    (fun (module M1 : MS.S) ((module M2) : (module MS.S)) ->
      (module M1 : MS.S), ((module M2) : (module MS.S)))
|};;

[%%expect{|
let module MS = struct module type S  = sig  end end in
  (fun _ -> ())
    (fun (module M1 : MS.S) ((module M2)  : (module MS.S)) ->
       (((module M1) : (module MS.S)), ((module M2) : (module MS.S))))
- : unit = ()
|}];;

run {| let foo : ('a -> 'a) @ portable = fun x -> x in foo |}

[%%expect{|
let (foo : 'a -> 'a) = ((fun x -> x : 'a -> 'a) : @ portable) in foo
- : unit = ()
|}];;

run {| let foo : 'a . ('a -> 'a) @ portable = fun x -> x in foo |}

[%%expect{|
let foo : ('a : value) . ('a -> 'a) @ portable = (fun x -> x : @ portable) in
foo
- : unit = ()
|}];;

run {|
  let module M = struct type t = { x : int } end in
  fun x -> let M.{ x } = M.{ x } in x
|}

[%%expect{|
let module M = struct type t = {
                        x: int } end in
  fun x -> let M.{ x }  = let open M in { x } in x
- : unit = ()
|}];;

run {| let foo : 'a -> 'a = fun x -> x in foo |}

[%%expect{|
let (foo : 'a -> 'a) = (fun x -> x : 'a -> 'a) in foo
- : unit = ()
|}];;

let run s =
  let pe = Parse.implementation (Lexing.from_string s) in
  let te,_,_,_,_,_ = Typemod.type_structure (Lazy.force Env.initial) pe in
  let ute = Untypeast.untype_structure te in
  Format.printf "%a@." Pprintast.structure ute
;;

[%%expect{|
val run : string -> unit = <fun>
|}];;

(* That test would hang before ocaml/ocaml#14105 *)
run {|type t = (::);; let f (x : t) = match x with (::) -> 4|}

[%%expect{|
type t =
  | (::)
let f (x : t) = match x with | (::) -> 4
- : unit = ()
|}];;

(***********************************)
(* Untypeast/pprintast correctly handle declaration modalities. *)

run_structure {|
  module State = struct
    type t = int
    external next : t -> t @@ portable = "%identity"
  end |};;

[%%expect{|
module State =
  struct type t = int
         external next : t -> t @@ portable = "%identity" end
- : unit = ()
|}];;

run_structure {|
  module type S = sig
    val x : int -> int @@ portable
  end |};;

[%%expect{|
module type S  = sig val x : int -> int @@ portable end
- : unit = ()
|}]

(***********************************)
(* The [ident] hook of the mapper sees each identifier together with the path
   that type checking resolved it to. As the tests below illustrate, this can be
   used, for example, to make the paths independent of module opens in scope.
 *)

let run s =
  let ps = Parse.implementation (Lexing.from_string s) in
  let ts, _, _, _, _, _ = Typemod.type_structure (Lazy.force Env.initial) ps in
  let qualify_paths =
    { Untypeast.default_mapper with
      ident =
        (fun _ _ path lid -> { lid with txt = Untypeast.lident_of_path path }) }
  in
  let structure = qualify_paths.structure qualify_paths ts in
  Format.printf "%a@." Pprintast.structure structure
;;

[%%expect{|
val run : string -> unit = <fun>
|}];;

(* Values: [length] comes from a local open, [xs] remains bound locally. *)
run {|
  module L = struct let length _ = 0 end
  let f xs = let open L in length xs
|};;

[%%expect{|
module L = struct let length _ = 0 end
let f xs = let open L in L.length xs
- : unit = ()
|}];;

(* Types and modules: inside [M], [t] is bound locally; after [open M], [t],
   [zero] and [Inner] resolve to items of [M]. *)
run {|
  module M = struct
    type t = int
    let zero : t = 0
    module Inner = struct end
  end
  open M
  let f (x : t) = (x, zero)
  module I = Inner
|};;

[%%expect{|
module M =
  struct type t = int
         let (zero : t) = (0 : t)
         module Inner = struct  end end
open M
let f (x : M.t) = (x, M.zero)
module I = M.Inner
- : unit = ()
|}];;

(* Unboxed types: after [open M], [r#] resolves to the unboxed version of
   [M.r]. *)
run {|
  module M = struct type r = { x : int } end
  open M
  type s = { y : int }
  let f (a : r#) (_ : s#) = a
|};;

[%%expect{|
module M = struct type r = {
                    x: int } end
open M
type s = {
  y: int }
let f (a : M.r#) (_ : s#) = a
- : unit = ()
|}];;

(* Module types: [S] resolves to the module type in [O] instead of the outer
   [S]. *)
run {|
  module type S = sig end
  module O = struct
    module type S = sig val x : int end
  end
  open O
  module F (X : S) = X
  let pack (m : (module S)) = m
|};;

[%%expect{|
module type S  = sig  end
module O = struct module type S  = sig val x : int end end
open O
module F(X:O.S) = X
let pack (m : (module O.S)) = m
- : unit = ()
|}];;

(* Modules in module types: the alias, the constraints, the substitution and
   the strengthening refer to [Inner], which resolves to [M.Inner]. *)
run {|
  module M = struct
    module Inner = struct type t = int end
  end
  open M
  module type S = sig module N : sig type t end end
  module type Alias = sig module N = Inner end
  module type With = S with module N = Inner
  module type Subst = S with module N := Inner
  module type Local = sig module N := Inner val v : N.t end
  module type T = sig type t end
  module type Strengthened = T with Inner
|};;

[%%expect{|
module M = struct module Inner = struct type t = int end end
open M
module type S  = sig module N : sig type t end end
module type Alias  = sig module N = M.Inner end
module type With  = S with module N = M.Inner
module type Subst  = S with module N := M.Inner
module type Local  = sig module N := M.Inner val v : N.t end
module type T  = sig type t end
module type Strengthened  = T with M.Inner
- : unit = ()
|}];;

(* Opens: the module of an open in a pattern, a type, a signature, or a class
   is [M], which resolves to [O.M]. *)
run {|
  module O = struct
    module M = struct type t = int let x = 1 end
  end
  open O
  let f (y : M.(t)) = match y with M.(_) -> M.x
  module type S = sig open M val v : t end
  class c = let open M in object method m = x end
|};;

[%%expect{|
module O = struct module M = struct type t = int
                                    let x = 1 end end
open O
let f (y : O.M.(O.M.t)) = match y with | O.M.(_)  -> O.M.x
module type S  = sig open O.M val v : O.M.t end
class c = let open O.M in object method m = O.M.x end
- : unit = ()
|}];;

(* Extensible types and extension constructors: [t], [A] and [X] resolve to
   items of [E]. *)
run {|
  module E = struct
    type t = ..
    type t += A
    exception X
  end
  open E
  type t += B
  type t += C = A
  exception Y = X
  let a = [%extension_constructor A]
|};;

[%%expect{|
module E = struct type t = ..
                  type t +=
                    | A
                  exception X  end
open E
type E.t +=
  | B
type E.t +=
  | C = E.A
exception Y = E.X
let a = [%ocaml.extension_constructor E.A]
- : unit = ()
|}];;

(* Extension constructors in expressions and patterns: [A] and [X] resolve to
   items of [E]. An ordinary constructor ([Plain]) has no path and stays as
   written. *)
run {|
  module E = struct
    type t = ..
    type t += A
    exception X
    type u = Plain
  end
  open E
  let a = A
  let f = function X -> Plain | _ -> Plain
|};;

[%%expect{|
module E = struct type t = ..
                  type t +=
                    | A
                  exception X
                  type u =
                    | Plain  end
open E
let a = E.A
let f = function | E.X -> Plain | _ -> Plain
- : unit = ()
|}];;

(* Classes and class types: [c] and [ct] resolve to items of [M]. *)
run {|
  module M = struct
    class c = object method m = 1 end
    class type ct = object method m : int end
  end
  open M
  let o = new c
  let f (x : #ct) = x
  class d = c
  class type dt = ct
|};;

[%%expect{|
module M =
  struct
    class c = object method m = 1 end
    class type ct = object method  m : int end
  end
open M
let o = new M.c
let f (x :  #M.ct) = x
class d = M.c
class type dt = M.ct
- : unit = ()
|}];;

(* Self variables: the path of [self] is an internal identifier. *)
run {|
  class c = object (self)
    method m = 1
    method n = self#m
  end
|};;

[%%expect{|
class c = object (self) method m = 1 method n = self-4#m end
- : unit = ()
|}];;

(* Variant abbreviation patterns: [#t] resolves to [M.t]. *)
run {|
  module M = struct type t = [ `A | `B ] end
  open M
  let f = function #t -> ()
|};;

[%%expect{|
module M = struct type t = [ `A  | `B ] end
open M
let f = function | #M.t -> ()
- : unit = ()
|}];;
