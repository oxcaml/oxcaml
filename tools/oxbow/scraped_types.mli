type binding_type =
  | Value of Types.type_expr
  | Module of Types.module_type

type t

val scrape : Typedtree.structure -> t

val declarations : t -> Env.t
val find : t -> Ident.t -> binding_type option
val find_law : t -> Ident.t -> Typedtree.law_declaration option
val signature : t -> Types.signature
