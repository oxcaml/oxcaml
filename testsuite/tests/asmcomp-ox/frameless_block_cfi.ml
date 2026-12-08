(* TEST
 arch_arm64;
 native-compiler;
 setup-ocamlopt.byte-build-env;
 script = "sh ${test_source_directory}/frameless_block_cfi.sh";
 {
   flags = "-S";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   script;
 }{
   flags = "-S -reorder-blocks-random 1";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   script;
 }{
   flags = "-S -reorder-blocks-random 4";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   script;
 }
*)

(* A function allocates its frame only on the paths that need one, so a block
   that runs without the frame can be laid out after code that runs with it,
   or the reverse.  The unwind information (CFI) describes the code in the
   order it is laid out, and has to be set again at such a block.  It also has
   to be set before the code that calls the GC, which is laid out after the
   last block and runs with the frame.

   The script follows the CFI directives of the assembly code and checks that
   the CFA is the stack pointer at every return, that the return address has a
   rule at every call, and that it has none at a return other than the one of
   an epilogue.  These hold however this file is compiled: the functions below
   are only there to give blocks of both kinds, and [alloc_or_return] to give
   a call to the GC that does not depend on poll insertion.

   In the default order of these functions, blocks that run without the frame
   follow code that runs with it.  [-reorder-blocks-random] with seeds 1 and 4
   gives the reverse as well, and with seed 4 a block that calls [g] is laid
   out before the prologue of its function.  The order depends on the seed and
   on the name of the function, and the default order on the compiler: if
   these stop giving such blocks, the test passes without checking them. *)

let[@inline never] g x = Sys.opaque_identity x + 1

let[@inline never] call_or_return x = if x > 0 then g x + 1 else x

let[@inline never] return_or_call x = if x > 0 then x else g x + 1

let[@inline never] two_calls_or_return x y =
  if x > 0 then g x + 1 else if y > 0 then y else g y + 2

let[@inline never] calls_in_loop_or_return x n =
  if n > 0
  then (
    let r = ref x in
    for _ = 1 to n do
      r := g !r
    done;
    !r)
  else x

let[@inline never] alloc_or_return x = if x > 0 then Some (x, x + 1) else None
