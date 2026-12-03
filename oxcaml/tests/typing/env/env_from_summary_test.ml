(* An environment rebuilt from its summary (as tools rebuild the environments
   saved in .cmt files) binds the same names as the original. The programs have
   one or more uses of [here]: each is checked in the environment of that
   use. *)

open Env_test_util

let envs_at_here src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let tstr, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  let envs = ref [] in
  let expr sub (e : Typedtree.expression) =
    (match e.exp_desc with
    | Texp_ident { path = Pident id; _ } when Ident.name id = "here" ->
      envs := e.exp_env :: !envs
    | _ -> ());
    Tast_iterator.default_iterator.expr sub e
  in
  let it = { Tast_iterator.default_iterator with expr } in
  it.structure it tstr;
  List.rev !envs

(* Whether each kind of name is bound in [env]. *)
let bound env names =
  List.map
    (fun name ->
      ( Env.bound_value name env,
        Env.bound_type name env,
        Env.bound_module name env,
        Env.bound_modtype name env,
        Env.bound_class name env,
        Env.bound_cltype name env ))
    names

let names =
  ["x"; "t"; "E"; "N"; "S"; "c"; "ct"; "y"; "X"; "v"; "w"; "here"; "a"; "k"]

let check what src =
  List.iteri
    (fun i env ->
      let expected = bound env names in
      let from_cmt = Envaux.env_of_only_summary (Env.keep_only_summary env) in
      let from_summary =
        Envaux.env_from_summary ~allow_missing_modules:false (Env.summary env)
          Subst.identity
      in
      Printf.printf "%s, use %d: %s\n" what i
        (if
           bound from_cmt names = expected
           && bound from_summary names = expected
         then "same names bound"
         else "different names bound"))
    (envs_at_here src)

let () =
  check "definitions"
    {|
let here = ()
let x = 1
type t = T
type exn += E
module N = struct let y = 2 end
module type S = sig end
class c = object end
class type ct = object end
open N
kind_ k
let _ = here
|};
  check "functor argument"
    {|
let here = ()
module F (X : sig val y : int end) = struct let _ = here end
|};
  (* Matching on a GADT adds a local constraint and copies the types of the
     values. *)
  check "GADT match"
    {|
let here = ()
type _ g = I : int g
let f (type a) (x : a g) (y : a) = match x with I -> let _ = here in (y : int)
|};
  (* In an instance variable's initialiser, the other instance variables and
     [self] are unbound. *)
  check "instance variable"
    {|
let here = ()
class c = object (self) val v = 1 val w = here end
|}

(* Reducing the same environment twice gives the same reduced one. *)
let () =
  let env = typecheck "let x = 1" in
  Printf.printf "reducing twice gives the same environment: %b\n"
    (Env.keep_only_summary env == Env.keep_only_summary env)

(* Summaries that the type checker doesn't leave in the environment of an
   expression, built by hand: looking [A] up in the rebuilt environment fails as
   it would have in the original one. *)
let () =
  let rebuilt what summary =
    let env =
      Envaux.env_from_summary ~allow_missing_modules:false summary
        Subst.identity
    in
    match Env.lookup_module ~loc:Location.none (lid "A") env with
    | _ -> Printf.printf "%s: found\n" what
    | exception exn ->
      Format.printf "%s:@.%a@." what Location.report_exception exn
  in
  rebuilt "A unbound by recursion"
    (Env_module_unbound
       ( Env_empty,
         "A",
         Mod_unbound_illegal_recursion { container = Some "A"; unbound = "A" }
       ));
  (* A persistent module whose .cmi file is missing. *)
  rebuilt "persistent A"
    (Env_persistent (Env_empty, Ident.create_persistent "A"));
  (* The type checker only adds a functor argument right after the module that
     it is. *)
  Printf.printf "functor argument that isn't a module: %s\n"
    (outcome
       (fun () ->
         Envaux.env_from_summary ~allow_missing_modules:false
           (Env_functor_arg (Env_empty, Ident.create_local "A"))
           Subst.identity)
       found)

(* Rebuilding the opening of a missing module fails, unless missing modules are
   allowed. *)
let () =
  let summary =
    Env.Env_open (Env_empty, Pident (Ident.create_persistent "Missing"))
  in
  let rebuild what ~allow_missing_modules =
    match
      Envaux.env_from_summary ~allow_missing_modules summary Subst.identity
    with
    | _ -> Printf.printf "%s: rebuilt\n" what
    | exception (Envaux.Error _ as exn) ->
      Format.printf "%s:@.%a@." what Location.report_exception exn
  in
  rebuild "not allowing missing modules" ~allow_missing_modules:false;
  rebuild "allowing missing modules" ~allow_missing_modules:true;
  (* CR-someday: [Envaux]'s cache ignores [allow_missing_modules], so once the
     environment has been rebuilt allowing missing modules, it is returned even
     when they are not allowed. This should be an error. *)
  rebuild "not allowing missing modules, after allowing them"
    ~allow_missing_modules:false
