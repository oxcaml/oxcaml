type implementation =
  { expression : Model.Expr.t
  ; signature : Model.Type.signature
  ; dependencies : (Ident.t * Model.Type.signature) list
  }

val implementation :
  scraped_types:Scraped_types.t ->
  dependencies:(Ident.t * Types.signature) list ->
  Lambda.lambda ->
  implementation
