val intf :
  Typedtree.signature ->
  Model.Type.module_type

val impl :
  map_from_uid_to_type:(Types.type_expr Shape.Uid.Tbl.t) ->
  env:Env.t ->
  inferred_signature:Types.signature ->
  Lambda.lambda ->
  Model.Expr.t
