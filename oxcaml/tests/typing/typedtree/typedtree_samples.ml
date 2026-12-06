(* Small programs, one per construct of the typed tree, and how to type-check
   them. They are type-checked in the initial environment (no Stdlib), with
   every language extension enabled. *)

(* Link the printers that [Jkind] calls through references. *)
let () = ignore Printtyp.type_expr

let () =
  Language_extension.set_universe_and_enable_all
    Language_extension.Universe.maximal;
  (* Some samples are quotes and splices, whatever configure's default. *)
  Clflags.syntax_quotations := true;
  (* And effect handlers, whatever configure's keyword edition. *)
  Clflags.keyword_edition := Some "5.3";
  (* The samples are about the trees, not about warnings. *)
  ignore (Warnings.parse_options false "-a");
  Warnings.parse_alert_option "-all"

type sample =
  | Impl of string  (** A structure. *)
  | Intf of string  (** The items of a signature. *)

let source = function Impl s | Intf s -> s

(* Externals that the samples use. *)
let prelude =
  {|external ( + ) : int -> int -> int = "%addint"
external ( = ) : 'a -> 'a -> bool = "%equal"
external raise : exn -> 'a = "%raise"
|}

let impls =
  [ (* Constants *)
    "let _ = ('a', \"s\", {|s|}, {id|s|id})";
    "let _ = (1, 1s, 1S, 1l, 1L, 1n)";
    "let _ = (1.5, 1.5s)";
    "let f () = #(#'a', #1.5, #1.5s, #1m, #1s, #1S, #1l, #1L, #1n)";
    (* Structure items *)
    "let x = 1;; x";
    "let rec f x = g x and g x = f x";
    "external id : 'a -> 'a = \"%identity\"";
    "external id : 'a -> 'a @@ portable = \"%identity\"";
    "type t = A | B of int | C of { x : int; mutable y : int }";
    "type 'a t = 'a list constraint 'a = int";
    "type t = { x : int; mutable y : int; z : int @@ global }";
    "type t = #{ x : int; y : int }";
    "type t = ..;; type t += A;; type t += B = A";
    "type 'a t = ..;; type 'a t += private A of 'a";
    "exception E of int";
    "exception E;; exception F = E";
    "type t = C : ('a : value) 'b. 'a * 'b -> t";
    "module M = struct end";
    "module rec M : sig end = struct end and N : sig end = struct end";
    "module type S = sig end";
    "module M = struct type t = A end;; open M;; open! M";
    "class c = object end";
    "class type ct = object end";
    "module M = struct end;; include M";
    "let x = 1 [@@attr x]";
    "module type S = sig val x : int end;; module F (X : S) = struct let y = \
     X.x end;; let x = 1;; include functor F";
    "module type S = sig val x : int end;; module F (X : S) () = struct let y \
     = X.x end;; let x = 1;; include functor F";
    "[@@@attr]";
    "kind_ k = value";
    (* Module expressions *)
    "module F (X : sig end) = X;; module M = F (struct end)";
    "module F () = struct end;; module M = F ()";
    "module M : sig end @ portable = struct end";
    "module type S = sig end;; let f (x : (module S)) = (module (val x) : S)";
    "module F (_ : sig type t end) = struct end;; module M = F (struct type t \
     = int type u end)";
    "module M : sig val x : int end = struct let y = 2 let x = 1 end";
    "module M : sig val x : int end = struct module N = struct end let y = 2 \
     let x = 1 end";
    "module M : sig val f : 'a -> 'a end = struct external f : 'a -> 'a = \
     \"%identity\" end";
    "module F : functor (X : sig val x : int end) -> sig end = functor (X : \
     sig end) -> struct let y = 1 end";
    "module A = struct end;; module M : sig module N : sig end end = struct \
     module N = A end";
    "module M : sig val f : int -> int end = struct let poly_ f x = x end";
    (* Module types *)
    "module type S = functor (X : sig end) -> sig end";
    "module type S = functor () -> sig end";
    "module type S = sig end -> sig end";
    "module type S = sig type t end with type t = int";
    "module type S = sig type t end with type t := int";
    "module M = struct type t end;; module type S = sig module N : sig end end \
     with module N = M";
    "module M = struct end;; module type S = sig module N : sig end end with \
     module N := M";
    "module type S = sig module type T end with module type T = sig end";
    "module type S = sig module type T end with module type T := sig end";
    "module type S = sig kind_ k end with kind_ k = value";
    "module type S = sig kind_ k end with kind_ k := value";
    "module M = struct end;; module type S = module type of M";
    "module type T = sig type t end;; module M = struct type t end;; module \
     type S = T with M";
    (* Expressions *)
    "let f x = x";
    "module M = struct let x = 1 end;; let _ = M.x";
    "module F (X : sig end) = struct type t end;; module M = struct end;; type \
     t = F(M).t";
    "let f x (type a) (y : a) = y";
    "let f (g : 'a. 'a -> 'a) = g 1;; let _ = f (fun x -> x)";
    "let f : ('a. 'a -> 'a) -> int = fun g -> g 1";
    "let f (o : < m : 'a. 'a -> 'a >) = o#m 1";
    "let f (o : < m : ('a. 'a -> 'a) -> int >) = o#m (fun x -> x)";
    "module type S = sig end;; let f (x : (module S)) = x;; let _ = f (module \
     struct end)";
    "let poly_ f x = x;; let _ = f 1";
    "let f ~x ~y = x;; let g = f ~y:1";
    "let f x : (int -> int) @ portable = function _ -> 1";
    "let f ~x ?(y = 1) ?z () = x";
    "let f = fun (type a) (x : a) -> x";
    "type t = A | B;; let f = function A -> 1 | B -> 2";
    "let f x = match x with 1 -> 1 | _ -> 2";
    "exception E;; let f x = match x with exception E -> 1 | _ -> 2";
    "exception E;; let f x = try x with E -> 1";
    (* CR-someday: [Untypeast] drops the continuation variable of effect cases:
       it makes them [effect p, p] instead of [effect p, k]. *)
    "let f x = match x () with y -> y | effect _, k -> 1";
    "let f x = try x () with effect _, k -> 1";
    "let f () = #()";
    "let f () = (#true, #false)";
    "let _ = (1, 2)";
    "let _ = (~x:1, ~y:2, 3)";
    "let f () = #(1, 2)";
    "let f () = #(~x:1, 2)";
    "type t = A | B of int | C of int * int;; let _ = (A, B 1, C (1, 2))";
    "let _ = (`A, `B 1)";
    "type t = { x : int; y : int };; let f r = ({ x = 1; y = 2 }, { r with x = \
     1 })";
    "type t = #{ x : int; y : int };; let f r = (#{ x = 1; y = 2 }, #{ r with \
     x = 1 })";
    "type t = { mutable x : int [@atomic] };; let f r = [%atomic.loc r.x]";
    "type t = { mutable x : int };; let f r = r.x <- r.x";
    "type t = #{ x : int; y : int };; let f r = r.#x";
    "let _ = ([| 1; 2 |], [: 1; 2 :])";
    "type t = { x : int };; let f () = (.x)";
    "let f i = (.idx_imm(i))";
    "type t = { x : int; y : int };; let f (i : (t# array, t#) idx_mut) = \
     (.idx_mut(i).#x)";
    "let _ = [ x for x = 1 to 3 when x = 2 ]";
    "let _ = [| x for x = 3 downto 1 |]";
    "let _ = [: x for x in [: 1 :] :]";
    "let _ = [| x for x in [| 1 |] and y in [| 2 |] |]";
    "let f x = if x then 1 else 2";
    "let f x = if x then ()";
    "let f x = x (); x ()";
    "let f x = while x () do () done";
    "let f () = for i = 1 to 2 do () done; for i = 2 downto 1 do () done";
    "let f x = x#m";
    "class c = object end;; let f () = new c";
    "class c = object val mutable x = 1 method m = x <- 2; x method n = {< x = \
     3 >} end";
    "let f () = let mutable x = 1 in x <- 2; x";
    "let f () = let module M = struct end in ()";
    "let f () = let exception E in raise E";
    "let f x = assert x";
    "let f () = lazy 1";
    "let f () = object method m = 1 end";
    "module type S = sig end;; let f () = (module struct end : S)";
    "let ( let* ) x f = f x;; let ( and* ) x y = (x, y);; let f () = let* x = \
     1 and* y = 2 in x";
    "let ( let* ) x f = f x;; let f () = let* x = 1 in x";
    "type t = A;; let f (x : t) = match x with A -> 1 | _ -> .";
    "exception E;; let _ = [%extension_constructor E]";
    "module M = struct let x = 1 end;; let _ = let open M in x;; let _ = M.(x)";
    "let f () = [%probe \"p\" ()]";
    "let f () = [%probe_is_enabled \"p\"]";
    "let f () = exclave_ Some 1";
    "let f ~(call_pos : [%call_pos]) () = call_pos;; let _ = f ()";
    "let _ = [%src_pos]";
    "type t = { x : int; y : int };; let f r = overwrite_ r with { x = 1; y = \
     _ }";
    "let f () = <[ 1 ]>";
    "let f x = <[ $x ]>";
    (* Expression extras *)
    "let f x = (x :> int)";
    "let f x = (x : int :> int)";
    "let f x = (x : int)";
    "let f () = let _ = stack_ (Some 1) in ()";
    "let f x = let _ = (x : _ @ local) in ()";
    "type t = { x : int };; let f (r : t) = r.x";
    "let f x = let _ = borrow_ x in ()";
    "let f = fun (x : int) : int -> x";
    "let f x : int -> int = function _ -> 1";
    "let f x :> int -> int = function _ -> 1";
    "let f x : int -> int @ portable = function _ -> 1";
    (* CR-someday: [Untypeast] drops the modes of parameters. *)
    "let f = fun x @ local -> function _ -> 1";
    (* Patterns *)
    "module type S = sig end;; let f (module M : S) = ();; let g (module _ : \
     S) = ()";
    "type t = [ `A | `B ];; let f = function #t -> 1";
    "let f (x : int @ local) = ()";
    "module M = struct type t = A end;; let f = function M.(A) -> 1";
    "let f = function (x, _) as y -> y";
    "let f = function #() -> 1";
    "let f = function #true -> 1 | #false -> 2";
    "let f = function #(x, y) -> x";
    "type t = C : 'a * ('a -> int) -> t;; let f = function C (type a) ((x, g) \
     : a * _) -> g x";
    "let f = function `A -> 1 | `B x -> x";
    "let f = function Some x -> x | None -> 0";
    "module type S = sig end;; let f : (module S) -> unit = fun (module M) -> \
     ();; let g : (module S) -> unit = fun (module _) -> ()";
    "type t = { x : int; y : int };; let f = function { x; _ } -> x";
    "type t = #{ x : int; y : int };; let f = function #{ x; y } -> x";
    "let f = function [| x |] -> x | _ -> 1";
    "let f = function [: x :] -> x | _ -> 1";
    "let f = function lazy x -> x";
    "let f = function 1 | 2 -> 1 | _ -> 2";
    (* CR-someday: [Untypeast] drops [poly_], which makes the function
       layout-monomorphic. *)
    "let poly_ f x = x";
    (* Classes *)
    "class ['a] c (x : 'a) = object val v = x method m = v end;; class d = \
     [int] c 1";
    "class virtual c = object method virtual m : int val virtual v : int end";
    "class c (x : int) = let y = x in object method m = y end";
    "class c = (object end : object end)";
    "module M = struct end;; class c = let open M in object end";
    "class c = object (self) inherit object method n = 1 end as super method m \
     = super#n constraint 'a = 'a initializer () [@@@attr] end";
    "class c = object method m : 'a. 'a -> 'a = fun x -> x end";
    "class c = object method private m = 1 end";
    "class c = object (self) method m = 1 method n = self#m end";
    "class c = object method m = function (_ : int) -> 1 end";
    "class c ~x ~y = object end;; class d = c ~y:1";
    "class c = object (_ : < m : int; .. >) method m = 1 end";
    "class type ct = object inherit object end val v : int method m : int \
     constraint 'a = 'a [@@@attr] end";
    "class type ct = object end;; class type dt = ct";
    "module M = struct end;; class type ct = let open M in object end";
    "class f x = object method m : int = x end;; class c = f 1";
    (* Core types *)
    "let f (g : _ -> int) = g";
    "type 'a t = 'a -> 'a";
    "type t = int @ local -> int @ local";
    "type t = x:int -> ?y:int -> int";
    "type t = int * int";
    "type t = x:int * int";
    "type t = #(int * int)";
    "let f (x : < m : int; .. >) = x";
    "type t = < >;; type u = < t; m : int >";
    "class c = object end;; let f (x : #c) = x";
    "type t = (int as 'a) list";
    "let f (x : (_ as ('a : value)) list) = x";
    "type 'a t = [ `A | `B of 'a ];; type u = [ int t | `C ] -> int";
    "let f (x : [> `A ]) = x";
    "let f (x : [< `A | `B > `A ]) = x";
    "type t = { f : 'a. 'a -> 'a }";
    "module type S = sig type t end;; type t = (module S with type t = int)";
    "module M = struct type t end;; type t = M.(t)";
    "type t = <[ int ]> expr";
    "let f (x : <[ $('a) list ]> expr) = x";
    "type t = (type : value) list";
    "external f : (repr_ 'a). 'a -> 'a = \"%identity\"";
    "external f : layout_ l. ('a : l). 'a -> 'a = \"%identity\"";
    (* CR-someday: [Untypeast] drops the [%call_pos] constraint of a parameter,
       which makes it an ordinary labelled parameter, and prints the type
       [%call_pos] as [%call_pos_extension], which doesn't type-check. *)
    "let f ~(x : [%call_pos]) () = ()";
    "type t = call_pos:[%call_pos] -> unit";
    "type ('a : value) t = 'a";
    "let f : 'a. 'a -> 'a = fun x -> x";
    "let f : type a. a -> a = fun x -> x" ]

let intfs =
  [ "val x : int";
    "val x : int @@ portable";
    "external id : 'a -> 'a = \"%identity\"";
    "type t = A";
    "type t type u := t";
    "type t = .. type t += A";
    "exception E";
    "module M : sig end";
    "module M : sig end module N := M";
    "module rec M : sig end and N : sig end";
    "module type S";
    "module type S = sig end module type T := S";
    "module M : sig type t end open M";
    "module type S = sig end include S";
    "module type S = sig end include S @@ portable";
    "module type S = sig val x : int end module type F = functor (X : S) -> \
     sig val y : int end val x : int include functor F";
    "class c : object end";
    "class c : int -> object end";
    "class type ct = object end";
    "[@@@attr]";
    "kind_ k = value";
    "module M : sig end module N = M";
    "module F : functor (X : sig end) -> sig end";
    "module F : (sig end) @ local -> sig end @ local";
    "module F : functor () -> sig end" ]

let samples =
  List.map (fun s -> Impl s) impls @ List.map (fun s -> Intf s) intfs

let parse_impl src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "sample.ml";
  Parse.implementation lexbuf

let parse_intf src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "sample.mli";
  Parse.interface lexbuf

let env =
  lazy
    (let _, _, _, _, _, env =
       Typemod.type_structure (Lazy.force Env.initial) (parse_impl prelude)
     in
     env)

let type_impl src =
  let str, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force env) (parse_impl src)
  in
  Typecore.reset_delayed_checks ();
  str

(* The items of a signature are type-checked as the signature of a module
   type. *)
let type_intf src =
  let str = type_impl ("module type S = sig " ^ src ^ " end") in
  match str.str_items with
  | [ { str_desc =
          Tstr_modtype
            { mtd_type = Some { mty_desc = Tmty_signature sg; _ }; _ };
        _
      } ] ->
    sg
  | _ -> assert false

(* Print on one line. *)
let one_line pp x =
  let s = Format.asprintf "%a" pp x in
  let b = Buffer.create (String.length s) in
  let space = ref false in
  String.iter
    (function
      | ' ' | '\n' -> space := true
      | c ->
        if !space && Buffer.length b > 0 then Buffer.add_char b ' ';
        space := false;
        Buffer.add_char b c)
    s;
  Buffer.contents b

let print_error src exn =
  match Location.error_of_exn exn with
  | Some (`Ok err) ->
    Format.printf "%s@.  error: %a@." src Location.print_report err
  | Some `Already_displayed | None ->
    Format.printf "%s@.  exception: %s@." src (Printexc.to_string exn)
