(* The widths of the small (taggable) integers of [Scalar], tagged or not,
   through its interface: they are the integer types themselves, whatever the
   locality (which tagged integers don't have). *)

open Scalar.Integral.Taggable

let width t = Width.to_string (width t)

let () =
  Printf.printf "width of int8 (tagged): %s\n" (width (Value Int8));
  Printf.printf "width of int16# (untagged): %s\n" (width (Naked Int16));
  Printf.printf "int with its locality ignored: %s\n"
    (to_string (ignore_locality (Value Width.Int)))
