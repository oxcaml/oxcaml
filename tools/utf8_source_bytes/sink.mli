type t

val create : int -> t
val append : t -> int -> unit
val output : out_channel -> t -> unit
