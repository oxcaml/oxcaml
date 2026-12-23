(* A mixed record that another unit allocates, reads and copies. *)

type t =
  { name : string;
    mutable weight : float#;
    mutable count : int64_u
  }

let static = { name = "static"; weight = #1.5; count = #10L }

let[@inline never] make name weight count = { name; weight; count }

let[@inline never] weight t = t.weight

let[@inline never] bump t = t.count <- Stdlib_upstream_compatible.Int64_u.add t.count #1L

let unboxed = Stdlib_upstream_compatible.Float_u.of_float (Sys.opaque_identity 4.5)

let after = "after"

module M = struct
  let step = Stdlib_upstream_compatible.Int64_u.of_int (Sys.opaque_identity 3)

  let[@inline never] count () = Stdlib_upstream_compatible.Int64_u.add step static.count
end
