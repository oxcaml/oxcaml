(* TEST
 arch_arm64;
 include stdlib_upstream_compatible;
 setup-ocamlopt.byte-build-env;
 flags = "-O3 -S";
 ocamlopt.byte;
 script = "sh ${test_source_directory}/low_bits_equal_shifts.sh";
 script;
 run;
 check-program-output;
*)

module I = Stdlib_upstream_compatible.Int64_u

let[@inline never] f (w : I.t) =
  I.to_int (I.shift_right_logical w 32) lxor I.to_int (I.logand w #0xffffffffL)

(* Same computation but the compiler can't see amounts*)
let[@inline never] f_ref (w : I.t) =
  I.to_int (I.shift_right_logical w 
  (Sys.opaque_identity 32)) 
  lxor I.to_int (I.logand w 
  (Sys.opaque_identity #0xffffffffL))
let check w = 
  let w = I.of_int64 w in
  if f w <> f_ref w then Printf.printf 
"mismatch on %Lx\n" (I.to_int64 w)

let () =
  List.iter check
    [0L; 1L; -1L; Int64.min_int; Int64.max_int;
0xffffffffL; 0x80000000L];
  for _ = 1 to 10_000 do 
    check (Random.bits64 ())
  done
