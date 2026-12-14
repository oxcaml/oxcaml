(** Instead of isolating unsafe operations, consider the whole file unsafe.
    Set by the command-line argument [-full] (off by default). *)
val its_all_one_big_unsafe_operation : bool ref

val walk : To_model.implementation -> Model.Focus.t Misc.Stdlib.String.Map.t
