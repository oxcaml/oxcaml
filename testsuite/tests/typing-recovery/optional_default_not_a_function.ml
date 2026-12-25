(* TEST
   flags = " -typing-recovery";
   ocamlc_byte_exit_status = "2";
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
*)

let f : int = fun ?(x = 0) () -> x

let g : x:int -> int = fun ?(x = 0) () -> x

let h : int = fun ~(pos : [%call_pos]) () -> pos

let t : string = 10
