(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (= %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (action
  (progn
   (echo "ERROR: OXCAML_LLVM_BIN_DIR environment variable not set.\nLlvmize tests require a custom LLVM build.\nPlease set OXCAML_LLVM_BIN_DIR to the bin directory of your custom LLVM build.\nExample: export OXCAML_LLVM_BIN_DIR=/path/to/custom/llvm/bin\n")
   (bash "exit 1"))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets const_val.cmx const_val_main.cmx const_val.output.exe)
 (deps const_val.ml const_val_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} const_val.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} const_val_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} const_val.cmx const_val_main.cmx -opaque -o const_val.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps const_val.output.exe)
 (targets const_val.output.corrected)
 (action
  (with-outputs-to
   const_val.output.corrected
   (run ./const_val.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps const_val.output const_val.output.corrected)
 (action
  (diff const_val.output const_val.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets int_ops_stub.o int_ops_data.cmx int_ops.cmx int_ops_main.cmx int_ops.output.exe)
 (deps int_ops_stub.c int_ops_data.ml int_ops.ml int_ops_main.ml (glob_files %{project_root}/runtime/caml/*.h) %{project_root}/runtime/caml/domain_state.tbl)
 (action
  (progn
   (run %{cc} int_ops_stub.c -c -g -O3 -I %{project_root}/runtime)
   (run %{bin:ocamlopt.opt} int_ops_data.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} int_ops.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} int_ops_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} int_ops_stub.o int_ops_data.cmx int_ops.cmx int_ops_main.cmx -opaque -o int_ops.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps int_ops.output.exe)
 (targets int_ops.output.corrected)
 (action
  (with-outputs-to
   int_ops.output.corrected
   (run ./int_ops.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps int_ops.output int_ops.output.corrected)
 (action
  (diff int_ops.output int_ops.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets gcd_data.cmx gcd.cmx gcd_main.cmx gcd.output.exe)
 (deps gcd_data.ml gcd.ml gcd_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} gcd_data.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gcd.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gcd_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gcd_data.cmx gcd.cmx gcd_main.cmx -opaque -o gcd.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps gcd.output.exe)
 (targets gcd.output.corrected)
 (action
  (with-outputs-to
   gcd.output.corrected
   (run ./gcd.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps gcd.output gcd.output.corrected)
 (action
  (diff gcd.output gcd.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets array_rev_data.cmx array_rev.cmx array_rev_main.cmx array_rev.output.exe)
 (deps array_rev_data.ml array_rev.ml array_rev_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} array_rev_data.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} array_rev.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} array_rev_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} array_rev_data.cmx array_rev.cmx array_rev_main.cmx -opaque -o array_rev.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps array_rev.output.exe)
 (targets array_rev.output.corrected)
 (action
  (with-outputs-to
   array_rev.output.corrected
   (run ./array_rev.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps array_rev.output array_rev.output.corrected)
 (action
  (diff array_rev.output array_rev.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets float_ops.cmx float_ops_main.cmx float_ops.output.exe)
 (deps float_ops.ml float_ops_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} float_ops.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} float_ops_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} float_ops.cmx float_ops_main.cmx -opaque -o float_ops.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps float_ops.output.exe)
 (targets float_ops.output.corrected)
 (action
  (with-outputs-to
   float_ops.output.corrected
   (run ./float_ops.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps float_ops.output float_ops.output.corrected)
 (action
  (diff float_ops.output float_ops.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets multi_ret.cmx multi_ret_main.cmx multi_ret.output.exe)
 (deps multi_ret.ml multi_ret_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} multi_ret.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} multi_ret_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} multi_ret.cmx multi_ret_main.cmx -opaque -o multi_ret.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps multi_ret.output.exe)
 (targets multi_ret.output.corrected)
 (action
  (with-outputs-to
   multi_ret.output.corrected
   (run ./multi_ret.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps multi_ret.output multi_ret.output.corrected)
 (action
  (diff multi_ret.output multi_ret.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets indirect_call.cmx indirect_call_main.cmx indirect_call.output.exe)
 (deps indirect_call.ml indirect_call_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} indirect_call.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} indirect_call_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} indirect_call.cmx indirect_call_main.cmx -opaque -o indirect_call.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps indirect_call.output.exe)
 (targets indirect_call.output.corrected)
 (action
  (with-outputs-to
   indirect_call.output.corrected
   (run ./indirect_call.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps indirect_call.output indirect_call.output.corrected)
 (action
  (diff indirect_call.output indirect_call.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets extcalls_defn.o extcalls.cmx extcalls_main.cmx extcalls.output.exe)
 (deps extcalls_defn.c extcalls.ml extcalls_main.ml (glob_files %{project_root}/runtime/caml/*.h) %{project_root}/runtime/caml/domain_state.tbl)
 (action
  (progn
   (run %{cc} extcalls_defn.c -c -g -O3 -I %{project_root}/runtime)
   (run %{bin:ocamlopt.opt} extcalls.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} extcalls_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} extcalls_defn.o extcalls.cmx extcalls_main.cmx -opaque -o extcalls.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps extcalls.output.exe)
 (targets extcalls.output.corrected)
 (action
  (with-outputs-to
   extcalls.output.corrected
   (run ./extcalls.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps extcalls.output extcalls.output.corrected)
 (action
  (diff extcalls.output extcalls.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets data_decl.cmx data_decl.output.exe)
 (deps data_decl.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} data_decl.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} data_decl.cmx -opaque -o data_decl.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps data_decl.output.exe)
 (targets data_decl.output.corrected)
 (action
  (with-outputs-to
   data_decl.output.corrected
   (run ./data_decl.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps data_decl.output data_decl.output.corrected)
 (action
  (diff data_decl.output data_decl.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets exn_part1.cmx exn_part2.cmx exn_part3.cmx exn.output.exe)
 (deps exn_part1.ml exn_part2.ml exn_part3.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} exn_part1.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} exn_part2.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} exn_part3.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} exn_part1.cmx exn_part2.cmx exn_part3.cmx -opaque -o exn.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps exn.output.exe)
 (targets exn.output.corrected)
 (action
  (with-outputs-to
   exn.output.corrected
   (run ./exn.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps exn.output exn.output.corrected)
 (action
  (diff exn.output exn.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets alloc.cmx alloc.output.exe)
 (deps alloc.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} alloc.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} alloc.cmx -opaque -o alloc.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps alloc.output.exe)
 (targets alloc.output.corrected)
 (action
  (with-outputs-to
   alloc.output.corrected
   (run ./alloc.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps alloc.output alloc.output.corrected)
 (action
  (diff alloc.output alloc.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets tailcall2.cmx tailcall.cmx tailcall.output.exe)
 (deps tailcall2.ml tailcall.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} tailcall2.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} tailcall.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} tailcall2.cmx tailcall.cmx -opaque -o tailcall.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps tailcall.output.exe)
 (targets tailcall.output.corrected)
 (action
  (with-outputs-to
   tailcall.output.corrected
   (run ./tailcall.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps tailcall.output tailcall.output.corrected)
 (action
  (diff tailcall.output tailcall.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets switch.cmx switch.output.exe)
 (deps switch.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} switch.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} switch.cmx -opaque -o switch.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps switch.output.exe)
 (targets switch.output.corrected)
 (action
  (with-outputs-to
   switch.output.corrected
   (run ./switch.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps switch.output switch.output.corrected)
 (action
  (diff switch.output switch.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets cold.cmx cold_main.cmx cold.output.exe)
 (deps cold.ml cold_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} cold.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} cold_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} cold.cmx cold_main.cmx -opaque -o cold.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps cold.output.exe)
 (targets cold.output.corrected)
 (action
  (with-outputs-to
   cold.output.corrected
   (run ./cold.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps cold.output cold.output.corrected)
 (action
  (diff cold.output cold.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets csel_stub.o csel.cmx csel.output.exe)
 (deps csel_stub.c csel.ml (glob_files %{project_root}/runtime/caml/*.h) %{project_root}/runtime/caml/domain_state.tbl)
 (action
  (progn
   (run %{cc} csel_stub.c -c -g -O3 -I %{project_root}/runtime)
   (run %{bin:ocamlopt.opt} csel.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} csel_stub.o csel.cmx -opaque -o csel.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps csel.output.exe)
 (targets csel.output.corrected)
 (action
  (with-outputs-to
   csel.output.corrected
   (run ./csel.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps csel.output csel.output.corrected)
 (action
  (diff csel.output csel.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets gc_roots_stub.o gc_roots_lib.cmx gc_roots.cmx gc_roots_main.cmx gc_roots.output.exe)
 (deps gc_roots_stub.c gc_roots_lib.ml gc_roots.ml gc_roots_main.ml (glob_files %{project_root}/runtime/caml/*.h) %{project_root}/runtime/caml/domain_state.tbl)
 (action
  (progn
   (run %{cc} gc_roots_stub.c -c -g -O3 -I %{project_root}/runtime)
   (run %{bin:ocamlopt.opt} gc_roots_lib.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gc_roots.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gc_roots_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} gc_roots_stub.o gc_roots_lib.cmx gc_roots.cmx gc_roots_main.cmx -opaque -o gc_roots.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps gc_roots.output.exe)
 (targets gc_roots.output.corrected)
 (action
  (with-outputs-to
   gc_roots.output.corrected
   (run ./gc_roots.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps gc_roots.output gc_roots.output.corrected)
 (action
  (diff gc_roots.output gc_roots.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets stack_args_lib.cmx stack_args_llvm_lib.cmx stack_args.cmx stack_args_native.cmx stack_args_main.cmx stack_args.output.exe)
 (deps stack_args_lib.ml stack_args_llvm_lib.ml stack_args.ml stack_args_native.ml stack_args_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} stack_args_lib.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} stack_args_llvm_lib.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} stack_args.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} stack_args_native.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} stack_args_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} stack_args_lib.cmx stack_args_llvm_lib.cmx stack_args.cmx stack_args_native.cmx stack_args_main.cmx -opaque -o stack_args.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps stack_args.output.exe)
 (targets stack_args.output.corrected)
 (action
  (with-outputs-to
   stack_args.output.corrected
   (run ./stack_args.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps stack_args.output stack_args.output.corrected)
 (action
  (diff stack_args.output stack_args.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets prims_stub.o prims.cmx prims_main.cmx prims.output.exe)
 (deps prims_stub.c prims.ml prims_main.ml (glob_files %{project_root}/runtime/caml/*.h) %{project_root}/runtime/caml/domain_state.tbl)
 (action
  (progn
   (run %{cc} prims_stub.c -c -g -O3 -I %{project_root}/runtime)
   (run %{bin:ocamlopt.opt} prims.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} prims_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} prims_stub.o prims.cmx prims_main.cmx -opaque -o prims.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps prims.output.exe)
 (targets prims.output.corrected)
 (action
  (with-outputs-to
   prims.output.corrected
   (run ./prims.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps prims.output prims.output.corrected)
 (action
  (diff prims.output prims.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets nontail.cmx nontail_main.cmx nontail.output.exe)
 (deps nontail.ml nontail_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} nontail.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} nontail_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} nontail.cmx nontail_main.cmx -opaque -o nontail.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps nontail.output.exe)
 (targets nontail.output.corrected)
 (action
  (with-outputs-to
   nontail.output.corrected
   (run ./nontail.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps nontail.output nontail.output.corrected)
 (action
  (diff nontail.output nontail.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets migrate.cmx migrate_main.cmx migrate.output.exe)
 (deps migrate.ml migrate_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} migrate.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} migrate_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} migrate.cmx migrate_main.cmx -opaque -o migrate.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps migrate.output.exe)
 (targets migrate.output.corrected)
 (action
  (with-outputs-to
   migrate.output.corrected
   (run ./migrate.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps migrate.output migrate.output.corrected)
 (action
  (diff migrate.output migrate.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets module_quote'.cmx module_quote_main.cmx module_quote.output.exe)
 (deps module_quote'.ml module_quote_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} module_quote'.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} module_quote_main.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} module_quote'.cmx module_quote_main.cmx -opaque -o module_quote.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps module_quote.output.exe)
 (targets module_quote.output.corrected)
 (action
  (with-outputs-to
   module_quote.output.corrected
   (run ./module_quote.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps module_quote.output module_quote.output.corrected)
 (action
  (diff module_quote.output module_quote.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets tailcall_self.cmx tailcall_self.output.exe)
 (deps tailcall_self.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} tailcall_self.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -Oclassic -extension layouts_alpha -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} tailcall_self.cmx -opaque -o tailcall_self.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps tailcall_self.output.exe)
 (targets tailcall_self.output.corrected)
 (action
  (with-outputs-to
   tailcall_self.output.corrected
   (run ./tailcall_self.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps tailcall_self.output tailcall_self.output.corrected)
 (action
  (diff tailcall_self.output tailcall_self.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets afl.cmx afl.output.exe)
 (deps afl.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} afl.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -afl-instrument -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} afl.cmx -opaque -o afl.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps afl.output.exe)
 (targets afl.output.corrected)
 (action
  (with-outputs-to
   afl.output.corrected
   (run ./afl.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps afl.output afl.output.corrected)
 (action
  (diff afl.output afl.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets reraise_const.cmx reraise_const.output.exe)
 (deps reraise_const.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} reraise_const.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} reraise_const.cmx -opaque -o reraise_const.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps reraise_const.output.exe)
 (targets reraise_const.output.corrected)
 (action
  (with-outputs-to
   reraise_const.output.corrected
   (run ./reraise_const.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps reraise_const.output reraise_const.output.corrected)
 (action
  (diff reraise_const.output reraise_const.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (targets startup_apply.cmx startup_apply_main.cmx startup_apply.output.exe)
 (deps startup_apply.ml startup_apply_main.ml)
 (action
  (progn
   (run %{bin:ocamlopt.opt} startup_apply.ml -c -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} startup_apply_main.ml -c -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -dno-asm-comments -enable-poll-insertion -llvm-verify-safepoints -g -O3 -no-flambda2-simplify-stubs -opaque -S -dump-into-file -dcmm -dcfg -dlinear)
   (run %{bin:ocamlopt.opt} startup_apply.cmx startup_apply_main.cmx -opaque -experimental-llvm-backend -llvm-path %{env:OXCAML_LLVM_BIN_DIR=} -o startup_apply.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps startup_apply.output.exe)
 (targets startup_apply.output.corrected)
 (action
  (with-outputs-to
   startup_apply.output.corrected
   (run ./startup_apply.output.exe))))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{architecture} "amd64")
   (<> %{env:OXCAML_LLVM_BIN_DIR=} "")))
 (alias runtest-llvmize)
 (deps startup_apply.output startup_apply.output.corrected)
 (action
  (diff startup_apply.output startup_apply.output.corrected)))

