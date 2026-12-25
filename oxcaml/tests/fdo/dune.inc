(executables
 (names fdo_counters cmm_switch_counters selection_counters
  simplify_terminator_counters ssa_counters cfg_to_linear_counters
  metadata_format perf_script_parsing fdo_profile_queries)
 (modules test_ir fdo_counters cmm_switch_counters selection_counters
  simplify_terminator_counters ssa_counters cfg_to_linear_counters
  metadata_format perf_script_parsing fdo_profile_queries)
 (libraries ocamloptcomp fdo_decode))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to fdo_counters.output.corrected (run ./fdo_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps fdo_counters.output fdo_counters.output.corrected)
 (action (diff fdo_counters.output fdo_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   cmm_switch_counters.output.corrected
   (run ./cmm_switch_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps cmm_switch_counters.output cmm_switch_counters.output.corrected)
 (action (diff cmm_switch_counters.output cmm_switch_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   selection_counters.output.corrected
   (run ./selection_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps selection_counters.output selection_counters.output.corrected)
 (action (diff selection_counters.output selection_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   simplify_terminator_counters.output.corrected
   (run ./simplify_terminator_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify_terminator_counters.output
  simplify_terminator_counters.output.corrected)
 (action
  (diff simplify_terminator_counters.output
   simplify_terminator_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to ssa_counters.output.corrected (run ./ssa_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps ssa_counters.output ssa_counters.output.corrected)
 (action (diff ssa_counters.output ssa_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   cfg_to_linear_counters.output.corrected
   (run ./cfg_to_linear_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps cfg_to_linear_counters.output cfg_to_linear_counters.output.corrected)
 (action
  (diff cfg_to_linear_counters.output cfg_to_linear_counters.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to metadata_format.output.corrected (run ./metadata_format.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps metadata_format.output metadata_format.output.corrected)
 (action (diff metadata_format.output metadata_format.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   perf_script_parsing.output.corrected
   (run ./perf_script_parsing.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps perf_script_parsing.output perf_script_parsing.output.corrected)
 (action (diff perf_script_parsing.output perf_script_parsing.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   fdo_profile_queries.output.corrected
   (run ./fdo_profile_queries.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps fdo_profile_queries.output fdo_profile_queries.output.corrected)
 (action (diff fdo_profile_queries.output fdo_profile_queries.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   function_ids.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never %{dep:function_ids.ml})
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never -o function_ids.edited.cmx
     %{dep:function_ids_edited.ml})
    (run %{exe:tools/fdo_annotations.exe} compare-entries function_ids.raw.fl
     function_ids.edited.raw.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps function_ids.output function_ids.output.corrected)
 (action (diff function_ids.output function_ids.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   body_hash.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never %{dep:body_hash.ml})
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never -o body_hash.edited.cmx
     %{dep:body_hash_edited.ml})
    (run %{exe:tools/fdo_annotations.exe} compare-entries body_hash.raw.fl
     body_hash.edited.raw.fl)
    (run %{exe:tools/fdo_annotations.exe} compare-counters body_hash.raw.fl
     body_hash.edited.raw.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps body_hash.output body_hash.output.corrected)
 (action (diff body_hash.output body_hash.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   instrumentation.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never %{dep:instrumentation.ml})
    (run %{exe:tools/fdo_annotations.exe} list instrumentation.raw.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps instrumentation.output instrumentation.output.corrected)
 (action (diff instrumentation.output instrumentation.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   simplify.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after simplify -color never %{dep:simplify.ml})
    (run %{exe:tools/fdo_annotations.exe} list simplify.simplify.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify.output simplify.output.corrected)
 (action (diff simplify.output simplify.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   simplify_o3_reaper.output.corrected
   (progn
    (run mkdir -p o3_reaper)
    (run %{bin:ocamlopt.opt} -c -O3 -flambda2-reaper -no-reaper-local-fields
     -fdo-counters -fexpr-print-fdo-counters -fexpr-print-branch-annotations
     -dflambda-heavy-invariants -dfexpr-annot-after reaper -color never -o
     o3_reaper/simplify.cmx %{dep:simplify.ml})
    (run %{exe:tools/fdo_annotations.exe} list o3_reaper/simplify.reaper.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify_o3_reaper.output simplify_o3_reaper.output.corrected)
 (action (diff simplify_o3_reaper.output simplify_o3_reaper.output.corrected)))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   to_cmm.output.corrected
   (progn
    (run mkdir -p to_cmm)
    (with-stderr-to
     to_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -dcmm -fdo-counters -fexpr-print-fdo-counters
      -fexpr-print-branch-annotations -dflambda-heavy-invariants
      -dfexpr-annot-after simplify -color never -o to_cmm/constructs.cmx
      %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     to_cmm/constructs.simplify.fl to_cmm.constructs.cmx.dump)
    (run %{exe:tools/fdo_annotations.exe} list to_cmm.constructs.cmx.dump)
    (run mkdir -p to_cmm_fast_path)
    (with-stderr-to
     to_cmm_fast_path.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -caml-apply-inline-fast-path -dcmm
      -fdo-counters -fexpr-print-fdo-counters -fexpr-print-branch-annotations
      -dflambda-heavy-invariants -dfexpr-annot-after simplify -color never -o
      to_cmm_fast_path/constructs.cmx %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     to_cmm_fast_path/constructs.simplify.fl
     to_cmm_fast_path.constructs.cmx.dump)
    (run %{exe:tools/fdo_annotations.exe} list
     to_cmm_fast_path.constructs.cmx.dump)
    (run mkdir -p to_cmm_o3_reaper)
    (with-stderr-to
     to_cmm_o3_reaper.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -flambda2-reaper -no-reaper-local-fields
      -dcmm -fdo-counters -fexpr-print-fdo-counters
      -fexpr-print-branch-annotations -dflambda-heavy-invariants
      -dfexpr-annot-after reaper -color never -o to_cmm_o3_reaper/simplify.cmx
      %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     to_cmm_o3_reaper/simplify.reaper.fl to_cmm_o3_reaper.simplify.cmx.dump)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps to_cmm.output to_cmm.output.corrected)
 (action (diff to_cmm.output to_cmm.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (with-stdout-to
   backend.output.corrected
   (progn
    (run mkdir -p backend_default_cmm)
    (with-stderr-to
     backend_default_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -fdo-metadata -dcmm -color never -o
      backend_default_cmm/constructs.cmx %{dep:constructs.ml}))
    (run mkdir -p backend_default_ir)
    (with-stderr-to
     backend_default_ir.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -fdo-metadata -dlinear -color never -o
      backend_default_ir/constructs.cmx %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_default_cmm.constructs.cmx.dump
     backend_default_ir.constructs.cmx.dump)
    (run mkdir -p backend_default_cmm)
    (with-stderr-to
     backend_default_cmm.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -fdo-metadata -dcmm -color never -o
      backend_default_cmm/simplify.cmx %{dep:simplify.ml}))
    (run mkdir -p backend_default_ir)
    (with-stderr-to
     backend_default_ir.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -fdo-metadata -dlinear -color never -o
      backend_default_ir/simplify.cmx %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_default_cmm.simplify.cmx.dump backend_default_ir.simplify.cmx.dump)
    (run mkdir -p backend_o3_cmm)
    (with-stderr-to
     backend_o3_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -dcmm -color never -o
      backend_o3_cmm/constructs.cmx %{dep:constructs.ml}))
    (run mkdir -p backend_o3_ir)
    (with-stderr-to
     backend_o3_ir.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -dlinear -color never -o
      backend_o3_ir/constructs.cmx %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_cmm.constructs.cmx.dump backend_o3_ir.constructs.cmx.dump)
    (run mkdir -p backend_o3_cmm)
    (with-stderr-to
     backend_o3_cmm.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -dcmm -color never -o
      backend_o3_cmm/simplify.cmx %{dep:simplify.ml}))
    (run mkdir -p backend_o3_ir)
    (with-stderr-to
     backend_o3_ir.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -dlinear -color never -o
      backend_o3_ir/simplify.cmx %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_cmm.simplify.cmx.dump backend_o3_ir.simplify.cmx.dump)
    (run mkdir -p backend_o3_merge_blocks_cmm)
    (with-stderr-to
     backend_o3_merge_blocks_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -dcmm
      -color never -o backend_o3_merge_blocks_cmm/constructs.cmx
      %{dep:constructs.ml}))
    (run mkdir -p backend_o3_merge_blocks_ir)
    (with-stderr-to
     backend_o3_merge_blocks_ir.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -dlinear
      -color never -o backend_o3_merge_blocks_ir/constructs.cmx
      %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_merge_blocks_cmm.constructs.cmx.dump
     backend_o3_merge_blocks_ir.constructs.cmx.dump)
    (run mkdir -p backend_o3_merge_blocks_cmm)
    (with-stderr-to
     backend_o3_merge_blocks_cmm.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -dcmm
      -color never -o backend_o3_merge_blocks_cmm/simplify.cmx
      %{dep:simplify.ml}))
    (run mkdir -p backend_o3_merge_blocks_ir)
    (with-stderr-to
     backend_o3_merge_blocks_ir.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -dlinear
      -color never -o backend_o3_merge_blocks_ir/simplify.cmx
      %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_merge_blocks_cmm.simplify.cmx.dump
     backend_o3_merge_blocks_ir.simplify.cmx.dump)
    (run mkdir -p backend_ssa_cmm)
    (with-stderr-to
     backend_ssa_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -use-ssa -ssa-validate -fdo-metadata -dcmm
      -color never -o backend_ssa_cmm/constructs.cmx %{dep:constructs.ml}))
    (run mkdir -p backend_ssa_ir)
    (with-stderr-to
     backend_ssa_ir.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -use-ssa -ssa-validate -fdo-metadata -dlinear
      -color never -o backend_ssa_ir/constructs.cmx %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_ssa_cmm.constructs.cmx.dump backend_ssa_ir.constructs.cmx.dump)
    (run mkdir -p backend_ssa_cmm)
    (with-stderr-to
     backend_ssa_cmm.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -use-ssa -ssa-validate -fdo-metadata -dcmm
      -color never -o backend_ssa_cmm/simplify.cmx %{dep:simplify.ml}))
    (run mkdir -p backend_ssa_ir)
    (with-stderr-to
     backend_ssa_ir.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -use-ssa -ssa-validate -fdo-metadata -dlinear
      -color never -o backend_ssa_ir/simplify.cmx %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_ssa_cmm.simplify.cmx.dump backend_ssa_ir.simplify.cmx.dump)
    (run mkdir -p backend_o3_ssa_cmm)
    (with-stderr-to
     backend_o3_ssa_cmm.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -ssa-validate -fdo-metadata -dcmm
      -color never -o backend_o3_ssa_cmm/constructs.cmx %{dep:constructs.ml}))
    (run mkdir -p backend_o3_ssa_ir)
    (with-stderr-to
     backend_o3_ssa_ir.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -ssa-validate -fdo-metadata
      -dlinear -color never -o backend_o3_ssa_ir/constructs.cmx
      %{dep:constructs.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_ssa_cmm.constructs.cmx.dump
     backend_o3_ssa_ir.constructs.cmx.dump)
    (run mkdir -p backend_o3_ssa_cmm)
    (with-stderr-to
     backend_o3_ssa_cmm.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -ssa-validate -fdo-metadata -dcmm
      -color never -o backend_o3_ssa_cmm/simplify.cmx %{dep:simplify.ml}))
    (run mkdir -p backend_o3_ssa_ir)
    (with-stderr-to
     backend_o3_ssa_ir.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -ssa-validate -fdo-metadata
      -dlinear -color never -o backend_o3_ssa_ir/simplify.cmx
      %{dep:simplify.ml}))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     backend_o3_ssa_cmm.simplify.cmx.dump backend_o3_ssa_ir.simplify.cmx.dump)
    (run %{exe:tools/fdo_annotations.exe} list
     backend_default_ir.constructs.cmx.dump)))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps backend.output backend.output.corrected)
 (action (diff backend.output backend.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (with-stdout-to
   metadata.output.corrected
   (progn
    (run mkdir -p metadata)
    (with-stderr-to
     metadata.actions.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-metadata-names -dlinear
      -color never -o metadata/actions.cmx %{dep:actions.ml}))
    (run %{bin:ocamlopt.opt} -o metadata/actions.exe metadata/actions.cmx)
    (with-stdout-to
     metadata.actions.metadata
     (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/actions.exe))
    (run %{exe:tools/fdo_annotations.exe} compare-sets metadata.actions.cmx.dump
     metadata.actions.metadata)
    (run mkdir -p metadata)
    (with-stderr-to
     metadata.constructs.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-metadata-names -dlinear
      -color never -o metadata/constructs.cmx %{dep:constructs.ml}))
    (run %{bin:ocamlopt.opt} -o metadata/constructs.exe metadata/constructs.cmx)
    (with-stdout-to
     metadata.constructs.metadata
     (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary
      metadata/constructs.exe))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     metadata.constructs.cmx.dump metadata.constructs.metadata)
    (run mkdir -p metadata)
    (with-stderr-to
     metadata.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-metadata-names -dlinear
      -color never -o metadata/simplify.cmx %{dep:simplify.ml}))
    (run %{bin:ocamlopt.opt} -o metadata/simplify.exe metadata/simplify.cmx)
    (with-stdout-to
     metadata.simplify.metadata
     (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/simplify.exe))
    (run %{exe:tools/fdo_annotations.exe} compare-sets
     metadata.simplify.cmx.dump metadata.simplify.metadata)
    (run cat metadata.actions.metadata)))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps metadata.output metadata.output.corrected)
 (action (diff metadata.output metadata.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (with-stdout-to
   decode_trace.output.corrected
   (progn
    (run mkdir -p decode_trace)
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -color never -o decode_trace/decode_trace_fold.cmx
     %{dep:decode_trace_fold.ml})
    (run mkdir -p decode_trace)
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I decode_trace
     -color never -o decode_trace/decode_trace.cmx %{dep:decode_trace.ml})
    (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -ccopt -no-pie -o decode_trace/decode_trace.exe
     %{dep:tools/singlestep_profiler.o} decode_trace/decode_trace_fold.cmx
     decode_trace/decode_trace.cmx)
    (system "./decode_trace/decode_trace.exe decode_trace/decode_trace.lbr")
    (run %{bin:oxcaml-fdo-decode} -dump-trace -perf-script-output
     decode_trace/decode_trace.lbr -binary decode_trace/decode_trace.exe)))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps decode_trace.output decode_trace.output.corrected)
 (action (diff decode_trace.output decode_trace.output.corrected)))

(rule
 (targets specialize.fdo)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (with-stdout-to
    specialize.profile.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p specialize)
      (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I specialize
       -color never -o specialize/specialize.cmx %{dep:specialize.ml})
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o specialize/specialize.exe
       %{dep:tools/singlestep_profiler.o} specialize/specialize.cmx)
      (system "./specialize/specialize.exe specialize/specialize.lbr")
      (run %{bin:oxcaml-fdo-decode} -o specialize.fdo -perf-script-output
       specialize/specialize.lbr -binary specialize/specialize.exe)
      (run %{bin:oxcaml-fdo-decode} -dump specialize.fdo -binary
       specialize/specialize.exe))))
   (with-stdout-to
    specialize.counts.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p specialize/counts)
      (with-stderr-to
       specialize.counts.specialize.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile specialize.fdo -dfdo -color never
        -o specialize/counts/specialize.cmx %{dep:specialize.ml}))
      (run cat specialize.counts.specialize.cmx.dump))))
   (with-stdout-to
    specialize.layout.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p specialize/layout)
      (with-stderr-to
       specialize.layout.specialize.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile specialize.fdo -fdo-reorder-blocks
        -dfdo -color never -o specialize/layout/specialize.cmx
        %{dep:specialize.ml}))
      (run grep -e "FDO block frequencies" -e "layout:"
       specialize.layout.specialize.cmx.dump))))
   (with-stdout-to
    specialize.call_graph.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p specialize/call_graph)
      (with-stderr-to
       specialize.call_graph.specialize.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile specialize.fdo
        -fdo-reorder-functions -dfdo -color never -o
        specialize/call_graph/specialize.cmx %{dep:specialize.ml}))
      (run grep -e "FDO block frequencies" -e "call from"
       specialize.call_graph.specialize.cmx.dump)))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps specialize.profile.output specialize.profile.output.corrected)
 (action (diff specialize.profile.output specialize.profile.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps specialize.counts.output specialize.counts.output.corrected)
 (action (diff specialize.counts.output specialize.counts.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps specialize.layout.output specialize.layout.output.corrected)
 (action (diff specialize.layout.output specialize.layout.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps specialize.call_graph.output specialize.call_graph.output.corrected)
 (action
  (diff specialize.call_graph.output specialize.call_graph.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")
   %{bin-available:ld.lld}))
 (action
  (with-stdout-to
   function_order.output.corrected
   (setenv
    OCAMLPARAM
    ""
    (progn
     (run mkdir -p function_order)
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-profile %{dep:specialize.fdo}
      -fdo-reorder-blocks -fdo-reorder-functions -color never -o
      function_order/specialize.cmx %{dep:specialize.ml})
     (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -ccopt -no-pie -ccopt -fuse-ld=lld -o
      function_order/specialize.exe %{dep:tools/singlestep_profiler.o}
      function_order/specialize.cmx)
     (pipe-stdout
      (run nm -n --defined-only function_order/specialize.exe)
      (run grep " [tT] camlSpecialize")
      (run cut "-d " -f3)))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")
   %{bin-available:ld.lld}))
 (deps function_order.output function_order.output.corrected)
 (action (diff function_order.output function_order.output.corrected)))

(rule
 (targets jump_table.fdo)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (with-stdout-to
    jump_table.profile.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p jump_table)
      (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I jump_table
       -color never -o jump_table/jump_table.cmx %{dep:jump_table.ml})
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o jump_table/jump_table.exe
       %{dep:tools/singlestep_profiler.o} jump_table/jump_table.cmx)
      (system "./jump_table/jump_table.exe jump_table/jump_table.lbr")
      (run %{bin:oxcaml-fdo-decode} -o jump_table.fdo -perf-script-output
       jump_table/jump_table.lbr -binary jump_table/jump_table.exe)
      (run %{bin:oxcaml-fdo-decode} -dump jump_table.fdo -binary
       jump_table/jump_table.exe))))
   (with-stdout-to
    jump_table.counts.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p jump_table/counts)
      (with-stderr-to
       jump_table.counts.jump_table.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile jump_table.fdo -dfdo -color never
        -o jump_table/counts/jump_table.cmx %{dep:jump_table.ml}))
      (run cat jump_table.counts.jump_table.cmx.dump))))
   (with-stdout-to
    jump_table.layout.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p jump_table/layout)
      (with-stderr-to
       jump_table.layout.jump_table.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile jump_table.fdo -fdo-reorder-blocks
        -dfdo -color never -o jump_table/layout/jump_table.cmx
        %{dep:jump_table.ml}))
      (run grep -e "FDO block frequencies" -e "layout:"
       jump_table.layout.jump_table.cmx.dump))))
   (with-stdout-to
    jump_table.call_graph.output.corrected
    (setenv
     OCAMLPARAM
     ""
     (progn
      (run mkdir -p jump_table/call_graph)
      (with-stderr-to
       jump_table.call_graph.jump_table.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile jump_table.fdo
        -fdo-reorder-functions -dfdo -color never -o
        jump_table/call_graph/jump_table.cmx %{dep:jump_table.ml}))
      (run grep -e "FDO block frequencies" -e "call from"
       jump_table.call_graph.jump_table.cmx.dump)))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps jump_table.profile.output jump_table.profile.output.corrected)
 (action (diff jump_table.profile.output jump_table.profile.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps jump_table.counts.output jump_table.counts.output.corrected)
 (action (diff jump_table.counts.output jump_table.counts.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps jump_table.layout.output jump_table.layout.output.corrected)
 (action (diff jump_table.layout.output jump_table.layout.output.corrected)))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps jump_table.call_graph.output jump_table.call_graph.output.corrected)
 (action
  (diff jump_table.call_graph.output jump_table.call_graph.output.corrected)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_default_without)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/body_hash.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/body_hash.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff body_hash.default.without.code body_hash.default.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_default_without)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/constructs.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/constructs.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff constructs.default.without.code constructs.default.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_default_without)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/function_ids.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/function_ids.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff function_ids.default.without.code function_ids.default.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_default_without)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/instrumentation.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/instrumentation.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff instrumentation.default.without.code instrumentation.default.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_default_without)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/simplify.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/simplify.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff simplify.default.without.code simplify.default.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_without)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/body_hash.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/body_hash.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff body_hash.o3.without.code body_hash.o3.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_without)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/constructs.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/constructs.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff constructs.o3.without.code constructs.o3.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_without)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/function_ids.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/function_ids.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff function_ids.o3.without.code function_ids.o3.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_without)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/instrumentation.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/instrumentation.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff instrumentation.o3.without.code instrumentation.o3.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_without)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/simplify.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/simplify.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff simplify.o3.without.code simplify.o3.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/body_hash.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/body_hash.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff body_hash.ssa.without.code body_hash.ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/constructs.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/constructs.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff constructs.ssa.without.code constructs.ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/function_ids.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/function_ids.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff function_ids.ssa.without.code function_ids.ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/instrumentation.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/instrumentation.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff instrumentation.ssa.without.code instrumentation.ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/simplify.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/simplify.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff simplify.ssa.without.code simplify.ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/body_hash.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/body_hash.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff body_hash.o3_ssa.without.code body_hash.o3_ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/constructs.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/constructs.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff constructs.o3_ssa.without.code constructs.o3_ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/function_ids.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/function_ids.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff function_ids.o3_ssa.without.code function_ids.o3_ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/instrumentation.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/instrumentation.cmx %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/instrumentation.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff instrumentation.o3_ssa.without.code instrumentation.o3_ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/simplify.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/simplify.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action (diff simplify.o3_ssa.without.code simplify.o3_ssa.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/body_hash.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/body_hash.cmx %{dep:body_hash.ml})
   (with-stdout-to
    body_hash.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/body_hash.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff body_hash.o3_merge_blocks.without.code
   body_hash.o3_merge_blocks.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/constructs.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/constructs.cmx %{dep:constructs.ml})
   (with-stdout-to
    constructs.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/constructs.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff constructs.o3_merge_blocks.without.code
   constructs.o3_merge_blocks.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/function_ids.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/function_ids.cmx %{dep:function_ids.ml})
   (with-stdout-to
    function_ids.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/function_ids.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff function_ids.o3_merge_blocks.without.code
   function_ids.o3_merge_blocks.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/instrumentation.cmx
    %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/instrumentation.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/instrumentation.cmx
    %{dep:instrumentation.ml})
   (with-stdout-to
    instrumentation.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/instrumentation.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff instrumentation.o3_merge_blocks.without.code
   instrumentation.o3_merge_blocks.with.code)))

(rule
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/simplify.o)
     (run sed "/file format/d")))
   (run mkdir -p codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/simplify.cmx %{dep:simplify.ml})
   (with-stdout-to
    simplify.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/simplify.o)
     (run sed "/file format/d"))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (diff simplify.o3_merge_blocks.without.code
   simplify.o3_merge_blocks.with.code)))
