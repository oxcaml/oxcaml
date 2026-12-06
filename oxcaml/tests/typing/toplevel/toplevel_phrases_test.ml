(* The toplevel paths of the type checker and of the printing of results, which
   the old expect tool used and oxpect, which compiles a test as one file,
   doesn't: each phrase is typed with [Typemod.type_toplevel_phrase], and its
   result printed with [Out_type.print_items] and [Oprint.out_phrase], as the
   toplevel does, without running it. The phrases come from tests that ran under
   the old expect tool. *)

open Typedtree

(* Link the printers that the type checker calls through references. *)
let () = ignore Printtyp.type_expr

let env = ref (Lazy.force Env.initial)

let sg = ref []

let value = Outcometree.Oval_stuff "<value>"

let out_phrase str sg' =
  match str.str_items with
  | [] -> Outcometree.Ophr_signature []
  | [{ str_desc = Tstr_eval (e, _, _); _ }] ->
    Outcometree.Ophr_eval (value, Out_type.tree_of_type_scheme e.exp_type)
  | _ ->
    Outcometree.Ophr_signature
      (Out_type.print_items
         (fun _ -> function Types.Sig_value _ -> Some value | _ -> None)
         !env sg')

let phrase src =
  Format.printf "# %s@." (String.trim src);
  let lexbuf = Lexing.from_string (src ^ ";;") in
  (* Definitions located in the toplevel session get the toplevel's hints. *)
  Location.init lexbuf "//toplevel//";
  try
    match Parse.toplevel_phrase lexbuf with
    | Ptop_dir { pdir_name = { txt = "mark_persistent_in_quotations"; _ }; _ }
      ->
      env := Ctype.mark_persistent_in_quotations !env
    | Ptop_dir _ -> ()
    | Ptop_def sstr ->
      Typecore.reset_delayed_checks ();
      let str, sg', names, _, newenv =
        Typemod.type_toplevel_phrase !env !sg sstr
      in
      let sg' = Typemod.Signature_names.simplify newenv names sg' in
      Typecore.force_delayed_checks ();
      let out =
        Printtyp.wrap_printing_env ~error:false !env (fun () ->
            out_phrase str sg')
      in
      env := newenv;
      sg := List.rev_append sg' !sg;
      !Oprint.out_phrase Format.std_formatter out
  with
  | Misc.Fatal_error ->
    (* The message is on stderr. *)
    Format.printf "Fatal error@."
  | exn -> Location.report_exception Format.std_formatter exn

let () =
  List.iter phrase
    [ (* What the phrases below use of the standard library, which isn't loaded
         here. *)
      "external ( = ) : 'a -> 'a -> bool = \"%equal\"\n\
       external ( + ) : int -> int -> int = \"%addint\"\n\
       type 'a ref = { mutable contents : 'a }\n\
       let ref x = { contents = x }";
      (* From testsuite/tests/tool-toplevel/redefinition_hints.ml (the hints
         about definitions in the toplevel session). *)
      "module Empty = struct end\n\
       type u = A\n\
       type v = B\n\
       module type S = sig end\n\
       let m = (module Empty:S)\n\
       module M = struct type 'a t = X of 'a end\n\
       let x = M.X (A,B,m)";
      "module type S = sig end\n\
       let m = (module Empty:S)\n\
       type u = A\n\
       type v = B\n\
       module M = struct type 'a t = X of 'a end\n\
       let y = M.X (A,B,m)";
      "let _ = x = y";
      (* From testsuite/tests/typing-misc/weak_variable_names.ml. *)
      "let r = ref None";
      "let p = (fun (x : 'weak2) -> x), ref None";
      (* Once [r]'s weak variable is known, its name is free again. *)
      "r.contents <- Some 1";
      "let r' = ref None";
      (* Evaluations, whose types the toplevel prints. *)
      "1 + 1";
      "let _ = fun x -> x";
      (* Type extensions and the items after them. *)
      "type 'a t = ..";
      "type 'a t += A of 'a | B\nlet z = 1";
      "type 'a t += C";
      (* An open in the toplevel exports what it opens. *)
      "module N = struct let w = 1 end";
      "open N";
      "open struct let q = 2 end";
      "w" ]

(* Phrases of other tests that ran under the old expect tool, which reach code
   that only their toplevel typing and printing reach. Each item is a phrase of
   its own, as the expect tool ran them, with the extensions of its test (and
   -principal for those whose code is only reached so). *)
let group ~from ?(principal = false) ?(extensions = []) phrases =
  Format.printf "@.(* From %s%s *)@." from
    (if principal then ", with -principal" else "");
  let saved =
    List.filter_map
      (fun (Language_extension.Exist.Pack e) ->
        Language_extension.get_command_line_string_if_enabled e)
      Language_extension.Exist.all
  in
  Clflags.principal := principal;
  List.iter (fun e -> Language_extension.enable_of_string_exn e) extensions;
  List.iter
    (fun src ->
      let lexbuf = Lexing.from_string src in
      Location.init lexbuf "//toplevel//";
      List.iter
        (function
          | Parsetree.Ptop_def items ->
            List.iter
              (fun (item : Parsetree.structure_item) ->
                let { Location.loc_start; loc_end; _ } = item.pstr_loc in
                phrase
                  (String.sub src loc_start.pos_cnum
                     (loc_end.pos_cnum - loc_start.pos_cnum)))
              items
          | Parsetree.Ptop_dir { pdir_loc = { loc_start; loc_end; _ }; _ } ->
            phrase
              (String.sub src loc_start.pos_cnum
                 (loc_end.pos_cnum - loc_start.pos_cnum)))
        (Parse.use_file lexbuf))
    phrases;
  Clflags.principal := false;
  Language_extension.disable_all ();
  List.iter Language_extension.enable_of_string_exn saved

let () =
  (* What the phrases below use of the standard library. *)
  List.iter phrase
    [ {|external ( ! ) : 'a ref -> 'a = "%field0"|};
      {|external ( := ) : 'a ref -> 'a -> unit = "%setfield0"|};
      {|external ( == ) : 'a -> 'a -> bool = "%eq"|};
      {|external ignore : 'a -> unit = "%ignore"|} ]

let () =
  group ~from:"testsuite/tests/printing-types/disambiguation.ml" ~principal:true
    [{|type 'a x = private [> `x] as 'a;;|}]

let () =
  group ~from:"testsuite/tests/typing-abstract-kinds/basics.ml"
    [ {|(*******************************************)
(* Test: Regression test for bug in nondep *)

(* Multiple applications of a functor whose result mentions the parameter's
   abstract kind shouldn't affect each other. *)

type ('a : any) id : value

module F (X : sig kind_ ka end) : sig
  val mk : ('a : X.ka). 'a id -> 'a id
end = struct
  let mk x = x
end|};
      {|(* As above, but with an [include functor] application. *)
module M_include_anon_functor = struct
  kind_ ka = value
  include functor (functor (X : sig kind_ ka end) -> struct
    let c = ref (None : (_ : X.ka) id option)
    let get () = !c
  end)
end
let () = M_include_anon_functor.c := (None : int id option)
let (_ : bool id option) = M_include_anon_functor.get ()|}
    ]

let () =
  group
    ~from:
      "testsuite/tests/typing-implicit-source-positions/application_via_option.ml"
    [ {|let f = fun ~(call_pos:[%call_pos]) () -> call_pos|};
      {|let _ = f ?call_pos:None ();|} ]

let () =
  group ~from:"testsuite/tests/typing-implicit-source-positions/expressions.ml"
    [ {|(* passing an argment explicitly as call_pos *)
let wrap x f g h ~here =
  match x with
  | `F -> f ~here
  | `G -> g ~(here : [%call_pos]) ()
  | `H -> h ~h_arg:(here : [%call_pos]) ()
;;|}
    ]

let () =
  group ~from:"testsuite/tests/typing-jkind-bounds/gadt.ml"
    [ {|(*********************************************************)
(* Unifying Tof_kind row_mores *)

(* this case is reduced from a real failure *)
type 'a t1 constraint 'a = [< `A ]
type 'a t2 = 'a t1
type 'a t3 = T : 'a t2 -> 'a t3|}
    ]

let () =
  group ~from:"testsuite/tests/typing-jkind-bounds/row.ml"
    [ {|(* Harder cases: row variables *)

(* CR layouts v2.8: These are both correct, but we could probably infer a more precise kind for both. Internal ticket 4294 *)
type ('a, 'b) t : immutable_data with 'a = [< `X | `Y of 'a] as 'b|}
    ]

let () =
  group ~from:"testsuite/tests/typing-layouts-addressable/basics.ml"
    [ {|(**** Printing of partially-solved sorts ****)

(* A wrapper made redundant by unification (here, the second component's
   variable is filled with [value]) is not printed back. *)
let bad (x : ('a : (value & float64) addressable)) (y : #('b * 'c)) =
  if true then x else y|}
    ]

let () =
  group ~from:"testsuite/tests/typing-layouts-box/kind_basics.ml"
    ~extensions:["layout_poly_alpha"; "layouts_alpha"]
    [ {|type t : (any & value) box
type bad = t v_req|};
      {|(* [box] is monotonic *)
type ('a : any box) any_box_req
type t : bits8 box
type ok = t any_box_req|};
      {|(* [_ box] is representable (as it's < scannable) *)
let f (x : 'a) (_ : 'a any_box_req) = x|}
    ]

let () =
  group
    ~from:
      "testsuite/tests/typing-layouts-products/typing_warnings_implicit_unboxed_records.ml"
    ~principal:true
    [ {|(* NOTE: When adding tests to this file, consider updating
   [typing-layouts-products/typing_warnings_unboxed_records.ml] *)

external ignore_product : ('a : value & value). 'a -> unit = "%ignore"|};
      {|module M = struct type foo = {x:int;y:int} end;;|};
      {|module F6 = struct
  open M
  let f r = ignore_product (r: foo#); #{ r with x = 3; a = 4 }
end;;|}
    ]

let () =
  group ~from:"testsuite/tests/typing-mode-polymorphism/functions.ml"
    ~principal:true
    ~extensions:
      [ "layout_poly_alpha";
        "mode_polymorphism_alpha";
        "mode_polymorphism_printing" ]
    [ {|let rec map f = function
  | [] -> []
  | x :: xs -> f x :: map f xs|};
      {|let foo (y @ portable) =
  let g () = y in
  let l = [(); (); ()] in
  let lg = map g l in
  use_portable lg|}
    ]

let () =
  group
    ~from:
      "testsuite/tests/typing-mode-polymorphism/mode_polymorphism_printing.ml"
    ~extensions:
      ["mode_polymorphism_alpha"; "mode_polymorphism_printing"; "unique"]
    [ {|let curry_acc_mismatch_imprecise f k a =
  ignore (f == (fun x (y @ local) z -> z));
  let h = f a in
  k (fun () -> let _ = h in ()); ()|};
      {|let empty_heads (x @ local once unforkable yielding)
    (f : a:int -> b:int -> _ @ local once -> _) g =
  exclave_ (if true then f x else fun ~a:_ -> g)|}
    ]

let () =
  group ~from:"testsuite/tests/typing-modes/atomic_loc.ml"
    [ {|(* Test for forbidding non-legacy comonadic modalities in [%atomic.loc] *)

(* This is allowed... *)
type 'a portable_atomic = { mutable contents : 'a @@ portable [@atomic] }|};
      {|(* ...but you can't make an [%atomic.loc] to the field *)
let foo (t : _ portable_atomic) = [%atomic.loc t.contents]|}
    ]

let () =
  group ~from:"testsuite/tests/typing-modes/currying.ml"
    [ {|let overapp ~(a @ local) ~b = (); fun ~c ~d -> ()

let () = overapp ~a:1 ~b:2 ~c:3 ~d:4|};
      {|let () = overapp ~b:2 ~a:1 ~c:3 ~d:4|} ]

let () =
  group ~from:"testsuite/tests/typing-modes/module.ml" ~extensions:["mode_alpha"]
    [ {|(* Abstract module types do not provide mode crossing. *)
module type Abstract = sig
  module type S
  module M : S
end

let abstract_alias ((module X) : (module Abstract) @ nonportable) =
  let module M : sig @@ portable module N = X.M end = struct
    module N = X.M
  end in
  ()|}
    ]

let () =
  group ~from:"testsuite/tests/typing-modes/val_modalities.ml"
    ~extensions:["layout_poly_alpha"; "mode_alpha"]
    [ {|module Inclusion_weakens_monadic = struct
    module M : sig
        val x : int ref @@ contended
    end = struct
        let x @ uncontended = ref 10
    end
    let _ = uncontended_use M.x
end|};
      {|module M @ nonportable = struct class foo = object end end
module N = (M : sig class foo : object end end @ portable)|}
    ]

let () =
  group ~from:"testsuite/tests/typing-modules/inclusion_errors_elision.ml"
    [ {|module A = struct
  type a and b and c and d
end

module type S = sig
  module B = A
end

module C : S = struct
  module B = struct
    type a and b and c and d and e and f and g and h
  end
end|}
    ]

let () =
  group ~from:"testsuite/tests/typing-modules/merge_constraint.ml"
    ~principal:true
    [ {|(** Merging and approximation ***)
(* The test are made inside module types, as they only focus on approximation
   and typechecking of signatures of recursive modules, hence the
   implementations are irrelevant. The tests for module type constraints can be
   found in [module_type_substitution.ml] *)

(** Module constraints during approximation **)

(*  Merging modules constraints during the approximation phase of typechecking
    recursive modules should result in the right approximated signature, with
    the right set of visible fields. Concrete constraints (where a module that
    is already an alias is replaced by an equivalent alias) are not tested as it
    is unsupported (issue #13897) *)

(* Approximating a signature with a module constraint should merge the module
   (abstract, shallow, non destructive case) *)
module type Module_Abstract_Shallow = sig
  module X0 : sig type t end
  module rec X : (sig module X1 : sig end end with module X1 = X0)
     and Y : sig type u = X.X1.t end
end|}
    ]

let () =
  group
    ~from:
      "testsuite/tests/typing-warnings/untagged_external_small_int_return.ml"
    [ {|(* Warning is not issued for [[@unboxed]] *)
external foo : int -> (int8 [@unboxed]) = "" "foo"
external foo : int -> (int16 [@unboxed]) = "" "foo"|}
    ]

let () =
  group ~from:"testsuite/tests/shadow_include/shadow_all.ml"
    [ {|(* Signatures *)

(* Tests that everything can be shadowed. *)

module type S = sig
  type t

  val unit : unit

  external e : unit -> unit = "%identity"

  module M : sig type t end

  module type T

  exception E

  type ext = ..
  type ext += C

  class c : object end

  class type ct = object end
end
;;|};
      {|module type Module_type_fail = sig
  include S
  module type U = T
  include S
end
;;|};
      {|(* Structures *)

(* Tests that everything can be shadowed. *)

module N = struct
  type t

  let unit = ()

  external e : unit -> unit = "%identity"

  module M = struct end

  module type T = sig end

  exception E

  type ext = ..
  type ext += C

  class c = object end

  class type ct = object end
end
;;|};
      {|module Extension = struct
  include N
  type ext += C2
  include N
end
;;|}
    ]

let () =
  group
    ~from:
      "Leo White (AI)'s later tests: \
       testsuite/tests/typing-misc/ambiguous_shadowed_label.ml"
    [ {|(* The ambiguity warning distinguishes shadowed types with the same name. *)

[@@@warning "+41"]
type r = { l : int }|};
      {|type r = { l : int }|};
      {|let f x = x.l|} ]

let () =
  group
    ~from:
      "Leo White (AI)'s later tests: \
       testsuite/tests/typing-warnings/fragile_matching_columns.ml"
    [ {|[@@@warning "+4"]

(* A match is fragile for a type if it would stay exhaustive when
   constructors are added to the type, i.e. if it has wildcards where values
   of the type are matched. *)

type a = A1 | A2|};
      {|type b = B1 | B2|};
      {|(* Fragile for both types. *)
let f = function (A1, _) -> 0 | (_, B1) -> 1 | (_, _) -> 2|};
      {|(* Not fragile: all the constructors of both types are listed. *)
let f = function (A1, _) -> 0 | (_, B1) -> 1 | (A2, B2) -> 2|};
      {|(* Constructors inside arrays count. *)
let f = function [| A1 |] -> 0 | _ -> 1|}
    ]

let () =
  group
    ~from:
      "Leo White (AI)'s later tests: \
       testsuite/tests/implicit-types/implicit_kind_conflicts.ml"
    [ {|(* A kind annotation on a type variable that has an implicit kind must
   agree with it. *)

[@@@implicit_kind: ('a : bits64)]

type ('a : value) t1|};
      {|type t3 = (int as ('a : value)) list|} ]

let () =
  group ~from:"testsuite/tests/typing-layouts-void/elide_void.ml"
    [ {|(* Typing of [@elide_void]. See also [elide_void_runtime.ml]. *)

type w : void
external w : unit -> w = "%unbox_unit"|};
      {|external id_first : (w [@elide_void]) -> 'a -> 'b = "%identity"
external add_mid : int -> (w [@ocaml.elide_void]) -> int -> int
  = "%addint"
external lab : a:int -> w:(w [@elide_void]) -> int -> int = "elide_stub"
external mixed : (w [@elide_void]) -> w -> int -> int
  = "elide_bytecode" "elide_native"
external file : (w [@elide_void]) -> string = "%loc_FILE"
external untagged :
  (int [@untagged]) -> (w [@elide_void]) -> (int [@untagged])
  = "elide_bytecode" "elide_native" [@@noalloc]
external hypot : float -> (w [@elide_void]) -> float -> float
  = "caml_hypot_float" "caml_hypot" [@@unboxed] [@@noalloc]|}
    ]

let () =
  group ~from:"testsuite/tests/typing-layouts-products/fat_ptr_typing.ml"
    [ {|(* Typing tests for the [@fat_ptr] attribute on external arguments. *)

(* Valid: a fat pointer (value & bits64) argument, on a [@@noalloc]
   external with a separate native name. *)
external ok : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]|}
    ]

let () =
  (* The types [expr] and [eval], which the initial environment has only if the
     extension is enabled when it is made, and the quotation syntax. *)
  env
    := Predef.add_runtime_metaprogramming_types
         (fun id decl env -> Env.add_type ~check:false id decl env)
         !env;
  Clflags.syntax_quotations := true;
  (* Adapted: the standard library isn't loaded here, so the [eval] stubs are
     externals, the package type's module type is local, and the type variables
     are renamed, as [@@@implicit_kind] above gives ['a] a kind. *)
  group ~from:"testsuite/tests/quotation/typing/eval/reductions.ml"
    ~extensions:["runtime_metaprogramming"]
    [ {|(* [eval] stub *)
external eval : 'p expr @ once -> 'p eval = "%identity"|};
      {|(* Polymorphic variants *)
(* closed variant *)
let f (x : <[[ `A of $('p) | `B of $('q) | `C ]]> expr)
    : [ `A of 'p eval | `B of 'q eval | `C ] = eval x|};
      {|(* Package types *)
module type OrderedType = sig type t val compare : t -> t -> int end
#mark_persistent_in_quotations
let f (x : <[(module OrderedType with type t = $('p)) -> unit]> expr)
    : (module OrderedType with type t = 'p eval) -> unit = eval x|};
      {|(* Composing evals: quoted [eval] stubs *)
external magic : 'p -> 'q = "%identity"
let eval0 : 'p expr @ once -> 'p eval = magic (fun x -> x)
let eval1 : <[ $('p) expr @ once -> $('p) eval ]> expr = magic <[fun x -> x]>|};
      {|let f (x : <[ $('p) expr ]> expr) : <[ $('p) eval ]> eval =
  eval0 <[ $eval1 $x ]>|};
      {|(* Concrete types reduce in nested evals *)
let f (x : <[int]> expr) : <[int]> eval =
  eval0 x|}
    ];
  Clflags.syntax_quotations := false

let () =
  (* Adapted: the functor's parameter has a module type of its own, as the
     standard library isn't loaded here (nor are its comparisons), and [type 'a
     t] is renamed, as [@@@implicit_kind] above gives ['a] a kind. *)
  group ~from:"testsuite/tests/typing-unique/rbtree.ml"
    ~extensions:["overwriting"; "mode_polymorphism_alpha"]
    [ {|external ( < ) : 'x -> 'x -> bool = "%lessthan"
external ( > ) : 'x -> 'x -> bool = "%greaterthan"|};
      {|type color = Red | Black

type ('k, 'v) tree =
  | Node of { color : color;
              left : ('k, 'v) tree;
              key : 'k @@ aliased many;
              value : 'v @@ aliased many;
              right : ('k, 'v) tree }
  | Leaf

let rec fold f b t =
  match t with
  | Node { left; key; value; right } ->
      fold f (f key value (fold f b left)) right
  | Leaf -> b

module Make_Unique_Okasaki(Ord : sig type t val compare : t -> t -> int end) = struct
  type 'e t = (Ord.t, 'e) tree

  let fold = fold

  let set_color c t =
    match t with
    | Node _ -> overwrite_ t with Node { color = c }
                                | Leaf -> assert false

let set_black = set_color Black
let set_red = set_color Red

  (* t is black and its left child is red *)
  let balance_left t =
    match t with
    | Node { left = l } ->
        begin match l with
        | Node { left = Node { color = Red } as ll; right = lr } ->
            overwrite_ l with
              Node { color = Red;
                     left  = overwrite_ ll with Node { color = Black };
                     right = overwrite_ t  with Node { color = Black; left = lr } }
        | Node { right = Node { color = Red; left = lrl; right = lrr } as lr } ->
            overwrite_ lr with
              Node { color = Red;
                     left  = overwrite_ l with Node { color = Black; right = lrl };
                     right = overwrite_ t with Node { color = Black; left = lrr } }
        | Node _ -> overwrite_ t with Node { color = Black; left = set_red l }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  (* t is black and its right child is red *)
  let balance_right t =
    match t with
    | Node { right = r } ->
        begin match r with
        | Node { right = Node { color = Red } as rr; left = rl } ->
            overwrite_ r with
              Node { color = Red;
                     left  = overwrite_ t  with Node { color = Black; right = rl };
                     right = overwrite_ rr with Node { color = Black } }
        | Node { left = Node { color = Red; left = rll; right = rlr } as rl } as r ->
            overwrite_ rl with
              Node { color = Red;
                     left  = overwrite_ t with Node { color = Black; right = rll };
                     right = overwrite_ r with Node { color = Black; left = rlr } }
        | Node _ -> overwrite_ t with Node { color = Black; right = set_red r }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  let[@tail_mod_cons] rec ins k v t =
    match t with
    | Leaf -> Node { color = Red; left = Leaf; key = k; value = v; right = Leaf }
    | Node { key; left; right } ->
        match Ord.compare k key with
        | c when c < 0 -> begin
            match left with
            | Node { color = Red } ->
                balance_left (overwrite_ t with Node { left = ins k v left }) [@nontail]
            | _ -> overwrite_ t with Node { left = ins k v left } end
        | c when c > 0 -> begin
            match right with
            | Node { color = Red } ->
                balance_right (overwrite_ t with Node { right = ins k v right }) [@nontail]
            | _ -> overwrite_ t with Node { right = ins k v right } end
        | _ (* k == key *) -> overwrite_ t with Node { value = v }

  let insert k v t = set_black (ins k v t)
end|}
    ]
