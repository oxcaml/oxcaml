open Stdlib

(* [%box] and [%unbox] on masks, mixed with [%box_mask] and [%unbox_mask], as
   [mask# box = mask]. *)

external box : ('a : any). 'a -> 'a box = "%box" [@@layout_poly]
external unbox : ('a : any). 'a box -> 'a = "%unbox" [@@layout_poly]
external box_mask : mask# -> mask = "%box_mask"
external unbox_mask : mask -> mask# = "%unbox_mask"

external mask_of_int64 : int64 -> mask# = "" "mask_ret" [@@noalloc] [@@unboxed]
external int64_of_mask : mask# -> int64 = "" "mask_bits" [@@noalloc] [@@unboxed]

let eq l r = if l <> r then Printf.printf "%016Lx <> %016Lx\n" l r

let[@inline never] check_mask m bits = eq (int64_of_mask m) bits

let[@inline never] unbox_mask_of_box (m : mask#) = unbox_mask (box m)

let[@inline never] unbox_of_box_mask (m : mask#) : mask# = unbox (box_mask m)

let () =
  check_mask (unbox_mask_of_box (mask_of_int64 0x5678L)) 0x5678L;
  check_mask (unbox_of_box_mask (mask_of_int64 0x9abcL)) 0x9abcL
