type t

val scrape : Typedtree.structure -> t

val env : t -> Env.t
val signature : t -> Types.signature
val find : t -> Ident.t -> Shape.Uid.t -> Types.type_expr option
val find_law : t -> Ident.t -> Typedtree.law_declaration option
