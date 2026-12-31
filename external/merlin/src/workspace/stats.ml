type t =
  { mtime : float
  ; size : int64
  ; inode : int
  ; device : int
  }

let equal a b =
  Float.equal a.mtime b.mtime
  && Int64.equal a.size b.size
  && Int.equal a.inode b.inode
  && Int.equal a.device b.device
;;

let pp fmt { mtime; size; inode; device } =
  Format.fprintf fmt "{ mtime = %.17g; size = %Ld; inode = %d; device = %d }"
    mtime size inode device
;;

let of_unix ({ st_mtime; st_size; st_ino; st_dev; _ } : Unix.LargeFile.stats) =
  { mtime = st_mtime; size = st_size; inode = st_ino; device = st_dev }
;;
