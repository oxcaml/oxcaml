module Int8_u = Stdlib_stable.Int8_u

type t8 : bits8 addressable

type tp : bits64 & bits8

(* [t8] and [tp] are abstract, so we use magic to make values of them. *)
external magic_make_addressable : ('a : any) ('b : any addressable). 'a -> 'b
  = "%identity"
  [@@layout_poly]

let[@inline never] [@local never] f_start () = ()

let _ = f_start ()

let[@inline never] [@local never] f_addressable_bits8 (x : t8) = x

let _ = f_addressable_bits8 (magic_make_addressable (Int8_u.of_int 42))

let[@inline never] [@local never] f_addressable_product (x : tp) = x

let _ = f_addressable_product (magic_make_addressable #(#7L, Int8_u.of_int 8))

type r_unboxed = { x : t8 } [@@unboxed]

let[@inline never] [@local never] f_unboxed_record (r : r_unboxed) = r.x

let _ = f_unboxed_record { x = magic_make_addressable (Int8_u.of_int 3) }

type rec_record =
  { hd : t8;
    tl : rec_record option
  }

let[@inline never] [@local never] f_rec_record (r : rec_record) =
  match r.tl with None -> r.hd | Some r' -> r'.hd

let _ =
  f_rec_record
    { hd = magic_make_addressable (Int8_u.of_int 1);
      tl = Some { hd = magic_make_addressable (Int8_u.of_int 2); tl = None }
    }

(* Singleton [inherit] records box according to their field's layout, whereas
   ordinary (addressable) fields box as tag-0 blocks. *)

type r_i8_inh = { inherit x : int8# }

type r_f64_inh = { inherit x : float# }

type r_f32_inh = { inherit x : float32_u }

type r_void_inh = { inherit x : unit# }

type r_i8 = { x : int8# }

type ur_i8 = #{ a : int8# }

type ur_i8_inh = #{ inherit a : int8# }

type inh_wrapping_addr = { inherit x : ur_i8 }

type inh_wrapping_inh = { inherit x : ur_i8_inh }

type r_pair_inh = { inherit p : #(int8# * float#) }

type r_void_and_inh =
  { u : unit#;
    inherit b : int8#
  }

let[@inline never] [@local never] f_i8_inh (r : r_i8_inh) = r.x

let[@inline never] [@local never] f_f64_inh (r : r_f64_inh) = r.x

let[@inline never] [@local never] f_f32_inh (r : r_f32_inh) = r.x

let[@inline never] [@local never] f_void_inh (r : r_void_inh) = r.x

let[@inline never] [@local never] f_i8 (r : r_i8) = r.x

let[@inline never] [@local never] f_inh_wrapping_addr (r : inh_wrapping_addr) =
  r.x.#a

let[@inline never] [@local never] f_inh_wrapping_inh (r : inh_wrapping_inh) =
  r.x.#a

let[@inline never] [@local never] f_pair_inh (r : r_pair_inh) = r.p

let[@inline never] [@local never] f_void_and_inh (r : r_void_and_inh) =
  let _ : unit# = r.u in
  r.b

(* CR box: it would be nice to print this with record or boxed syntax, rather
   than the raw int8 *)
let _ = f_i8_inh { x = Int8_u.of_int (-25) }

let _ = f_f64_inh { x = #3.25 }

(* CR box: We fall back to [RS.unknown Value], so [float32_u] prints as its raw
   tagged bit pattern. *)
let _ = f_f32_inh { x = -#2.5s }

let _ = f_void_inh { x = #() }

let _ = f_i8 { x = Int8_u.of_int (-25) }

let _ = f_inh_wrapping_addr { x = #{ a = Int8_u.of_int (-25) } }

let _ = f_inh_wrapping_inh { x = #{ a = Int8_u.of_int (-25) } }

let _ = f_pair_inh { p = #(Int8_u.of_int 5, #1.5) }

let _ = f_void_and_inh { u = #(); b = Int8_u.of_int (-17) }
