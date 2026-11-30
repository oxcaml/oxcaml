type maturity =
  | Stable
  | Beta
  | Alpha

(* Remember to update [Language_extension.Exist.all] when changing this type. *)
type _ t =
  | Comprehensions : unit t
  | Mode : maturity t
  | Unique : maturity t
  | Overwriting : unit t
  | Mode_polymorphism : maturity t
  | Mode_polymorphism_printing : unit t
  | Include_functor : unit t
  | Polymorphic_parameters : unit t
  | Immutable_arrays : unit t
  | Module_strengthening : unit t
  | Layouts : maturity t
  | SIMD : maturity t
  | Small_numbers : maturity t
  | Instances : unit t
  | Let_mutable : unit t
  | Layout_poly : maturity t
  | Runtime_metaprogramming : unit t
  | Rec_type_parameters : unit t
  | Laws : unit t
  | Type_directed_scalar_literal_disambiguation : unit t
  | Loop_control : unit t

(* When you update this, update [pair_of_string] below too. *)
let to_string : type a. a t -> string = function
  | Comprehensions -> "comprehensions"
  | Mode -> "mode"
  | Unique -> "unique"
  | Overwriting -> "overwriting"
  | Mode_polymorphism -> "mode_polymorphism"
  | Mode_polymorphism_printing -> "mode_polymorphism_printing"
  | Include_functor -> "include_functor"
  | Polymorphic_parameters -> "polymorphic_parameters"
  | Immutable_arrays -> "immutable_arrays"
  | Module_strengthening -> "module_strengthening"
  | Layouts -> "layouts"
  | SIMD -> "simd"
  | Small_numbers -> "small_numbers"
  | Instances -> "instances"
  | Let_mutable -> "let_mutable"
  | Layout_poly -> "layout_poly"
  | Runtime_metaprogramming -> "runtime_metaprogramming"
  | Rec_type_parameters -> "rec_type_parameters"
  | Laws -> "laws"
  | Type_directed_scalar_literal_disambiguation ->
    "type_directed_scalar_literal_disambiguation"
  | Loop_control -> "loop_control"
