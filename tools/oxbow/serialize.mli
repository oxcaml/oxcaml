val intf : Model.Type.module_type -> Json.t
val impl : Model.Obligation.t list -> Json.t
val precondition : Model.Focus.precondition -> Json.t
val focus : Model.Focus.t -> Json.t
val focuses : Model.Focus.t Misc.Stdlib.String.Map.t -> Json.t
