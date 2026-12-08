(executable (name fdo_counters) (modules fdo_counters) (libraries ocamlcommon))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to fdo_counters.output.corrected (run ./fdo_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps fdo_counters.output fdo_counters.output.corrected)
 (action (diff fdo_counters.output fdo_counters.output.corrected)))

(executable
 (name metadata_format)
 (modules metadata_format)
 (libraries ocamlcommon))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to metadata_format.output.corrected (run ./metadata_format.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps metadata_format.output metadata_format.output.corrected)
 (action (diff metadata_format.output metadata_format.output.corrected)))

(executable
 (name perf_script_parsing)
 (modules perf_script_parsing)
 (libraries fdo_decode))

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

(executable
 (name fdo_profile_queries)
 (modules fdo_profile_queries)
 (libraries ocamlcommon))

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

(executable
 (name cmm_switch_counters)
 (modules cmm_switch_counters)
 (libraries ocamloptcomp))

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

(executable
 (name selection_counters)
 (modules selection_counters)
 (libraries ocamloptcomp))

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

(executable
 (name simplify_terminator_counters)
 (modules simplify_terminator_counters)
 (libraries ocamloptcomp))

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

(executable (name ssa_counters) (modules ssa_counters) (libraries ocamloptcomp))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to ssa_counters.output.corrected (run ./ssa_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps ssa_counters.output ssa_counters.output.corrected)
 (action (diff ssa_counters.output ssa_counters.output.corrected)))

(executable
 (name cfg_to_linear_counters)
 (modules cfg_to_linear_counters)
 (libraries ocamloptcomp))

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

(executable
 (name branch_relaxation_counters)
 (modules branch_relaxation_counters)
 (libraries ocamloptcomp))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   branch_relaxation_counters.output.corrected
   (run ./branch_relaxation_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps branch_relaxation_counters.output
  branch_relaxation_counters.output.corrected)
 (action
  (diff branch_relaxation_counters.output
   branch_relaxation_counters.output.corrected)))

(executable
 (name merge_blocks_counters)
 (modules merge_blocks_counters)
 (libraries ocamloptcomp))

(rule
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   merge_blocks_counters.output.corrected
   (run ./merge_blocks_counters.exe))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps merge_blocks_counters.output merge_blocks_counters.output.corrected)
 (action
  (diff merge_blocks_counters.output merge_blocks_counters.output.corrected)))

(rule
 (targets function_ids.output.corrected)
 (deps function_ids.ml function_ids_edited.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
    -fexpr-print-branch-annotations -dflambda-heavy-invariants
    -dfexpr-annot-after raw -color never function_ids.ml)
   (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
    -fexpr-print-branch-annotations -dflambda-heavy-invariants
    -dfexpr-annot-after raw -color never -o function_ids.edited.cmx
    function_ids_edited.ml)
   (with-stdout-to
    function_ids.output.corrected
    (run %{exe:tools/fdo_annotations.exe} compare-entries function_ids.raw.fl
     function_ids.edited.raw.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps function_ids.output function_ids.output.corrected)
 (action (diff function_ids.output function_ids.output.corrected)))

(rule
 (targets body_hash.output.corrected)
 (deps body_hash.ml body_hash_edited.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
    -fexpr-print-branch-annotations -dflambda-heavy-invariants
    -dfexpr-annot-after raw -color never body_hash.ml)
   (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
    -fexpr-print-branch-annotations -dflambda-heavy-invariants
    -dfexpr-annot-after raw -color never -o body_hash.edited.cmx
    body_hash_edited.ml)
   (with-stdout-to
    body_hash.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} compare-entries body_hash.raw.fl
      body_hash.edited.raw.fl)
     (run %{exe:tools/fdo_annotations.exe} compare-counters body_hash.raw.fl
      body_hash.edited.raw.fl))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps body_hash.output body_hash.output.corrected)
 (action (diff body_hash.output body_hash.output.corrected)))

(rule
 (targets instrumentation.output.corrected)
 (deps instrumentation.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
    -fexpr-print-branch-annotations -dflambda-heavy-invariants
    -dfexpr-annot-after raw -color never instrumentation.ml)
   (with-stdout-to
    instrumentation.output.corrected
    (run %{exe:tools/fdo_annotations.exe} list instrumentation.raw.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps instrumentation.output instrumentation.output.corrected)
 (action (diff instrumentation.output instrumentation.output.corrected)))

(rule
 (targets simplify.output.corrected)
 (deps simplify.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -fdo-counters -fexpr-print-fdo-counters
      -fexpr-print-branch-annotations -dflambda-heavy-invariants
      -dfexpr-annot-after simplify -dfdo-dropped-counters -stop-after middle_end
      -color never simplify.ml)))
   (with-stdout-to
    simplify.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} list simplify.simplify.fl)
     (run cat simplify.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify.output simplify.output.corrected)
 (action (diff simplify.output simplify.output.corrected)))

(rule
 (targets simplify_reaper.output.corrected)
 (deps simplify.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run mkdir -p reaper)
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     reaper.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -flambda2-reaper -no-reaper-local-fields
      -fdo-counters -fexpr-print-fdo-counters -fexpr-print-branch-annotations
      -dflambda-heavy-invariants -dfexpr-annot-after simplify
      -dfexpr-annot-after reaper -dcmm -color never -o reaper/simplify.cmx
      simplify.ml)))
   (with-stdout-to
    simplify_reaper.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} compare-sets
      reaper/simplify.simplify.fl reaper/simplify.reaper.fl)
     (run %{exe:tools/fdo_annotations.exe} compare-sets
      reaper/simplify.reaper.fl reaper.simplify.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify_reaper.output simplify_reaper.output.corrected)
 (action (diff simplify_reaper.output simplify_reaper.output.corrected)))

(rule
 (targets to_cmm.output.corrected)
 (deps to_cmm.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run mkdir -p to_cmm_fast_path)
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     to_cmm.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -fdo-counters -fexpr-print-fdo-counters
      -fexpr-print-branch-annotations -dflambda-heavy-invariants
      -dfexpr-annot-after simplify -dcmm -color never -o to_cmm.cmx to_cmm.ml)))
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     to_cmm_fast_path.to_cmm.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -caml-apply-inline-fast-path -fdo-counters
      -fexpr-print-fdo-counters -fexpr-print-branch-annotations
      -dflambda-heavy-invariants -dfexpr-annot-after simplify -dcmm -color never
      -o to_cmm_fast_path/to_cmm.cmx to_cmm.ml)))
   (with-stdout-to
    to_cmm.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} compare-sets to_cmm.simplify.fl
      to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} list to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} compare-sets
      to_cmm_fast_path/to_cmm.simplify.fl to_cmm_fast_path.to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} list
      to_cmm_fast_path.to_cmm.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps to_cmm.output to_cmm.output.corrected)
 (action (diff to_cmm.output to_cmm.output.corrected)))

(rule
 (targets to_cmm_reaper.output.corrected)
 (deps to_cmm_reaper.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     to_cmm_reaper.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -flambda2-reaper -fdo-counters
      -fexpr-print-fdo-counters -fexpr-print-branch-annotations
      -dflambda-heavy-invariants -dfexpr-annot-after reaper -dcmm
      -dfdo-dropped-counters -color never to_cmm_reaper.ml)))
   (with-stdout-to
    to_cmm_reaper.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} compare-sets to_cmm_reaper.reaper.fl
      to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} list to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} dropped to_cmm_reaper.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps to_cmm_reaper.output to_cmm_reaper.output.corrected)
 (action (diff to_cmm_reaper.output to_cmm_reaper.output.corrected)))

(rule
 (targets to_cmm_probe.output.corrected)
 (deps to_cmm_probe.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     to_cmm_probe.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -fdo-counters -dcmm -dfdo-dropped-counters -color
      never to_cmm_probe.ml)))
   (with-stdout-to
    to_cmm_probe.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} list to_cmm_probe.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} dropped to_cmm_probe.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps to_cmm_probe.output to_cmm_probe.output.corrected)
 (action (diff to_cmm_probe.output to_cmm_probe.output.corrected)))

(rule
 (targets backend.output.corrected)
 (deps linear.ml cfg.ml to_cmm.ml to_cmm_reaper.ml simplify.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (progn
   (run mkdir -p backend_cmm backend_linear backend_o3_cmm backend_o3_linear
    backend_o3_ssa_cmm backend_o3_ssa_linear backend_o3_merge_blocks_cmm
    backend_o3_merge_blocks_linear)
   (with-stderr-to
    backend_cmm.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dcmm -color never
     -o backend_cmm/linear.cmx linear.ml))
   (with-stderr-to
    backend_linear.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_linear/linear.cmx linear.ml))
   (with-stderr-to
    backend_cmm.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dcmm -color never
     -o backend_cmm/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_linear.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_linear/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_cmm.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dcmm -color never
     -o backend_cmm/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_linear.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_linear/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_cmm.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dcmm -color never
     -o backend_cmm/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_linear.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_linear/to_cmm_reaper.cmx
     to_cmm_reaper.ml))
   (with-stderr-to
    backend_cmm.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dcmm -color never
     -o backend_cmm/simplify.cmx simplify.ml))
   (with-stderr-to
    backend_linear.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_linear/simplify.cmx
     simplify.ml))
   (with-stderr-to
    backend_o3_cmm.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dcmm -color
     never -o backend_o3_cmm/linear.cmx linear.ml))
   (with-stderr-to
    backend_o3_linear.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_o3_linear/linear.cmx
     linear.ml))
   (with-stderr-to
    backend_o3_cmm.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dcmm -color
     never -o backend_o3_cmm/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_o3_linear.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_o3_linear/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_o3_cmm.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dcmm -color
     never -o backend_o3_cmm/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_o3_linear.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_o3_linear/to_cmm.cmx
     to_cmm.ml))
   (with-stderr-to
    backend_o3_cmm.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dcmm -color
     never -o backend_o3_cmm/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_linear.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_o3_linear/to_cmm_reaper.cmx
     to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_cmm.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dcmm -color
     never -o backend_o3_cmm/simplify.cmx simplify.ml))
   (with-stderr-to
    backend_o3_linear.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -fdo-counters -dlinear
     -dfdo-dropped-counters -color never -o backend_o3_linear/simplify.cmx
     simplify.ml))
   (with-stderr-to
    backend_o3_ssa_cmm.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters -dcmm
     -color never -o backend_o3_ssa_cmm/linear.cmx linear.ml))
   (with-stderr-to
    backend_o3_ssa_linear.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters
     -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_ssa_linear/linear.cmx linear.ml))
   (with-stderr-to
    backend_o3_ssa_cmm.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters -dcmm
     -color never -o backend_o3_ssa_cmm/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_o3_ssa_linear.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters
     -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_ssa_linear/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_o3_ssa_cmm.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters -dcmm
     -color never -o backend_o3_ssa_cmm/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_o3_ssa_linear.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters
     -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_ssa_linear/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_o3_ssa_cmm.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters -dcmm
     -color never -o backend_o3_ssa_cmm/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_ssa_linear.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters
     -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_ssa_linear/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_ssa_cmm.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters -dcmm
     -color never -o backend_o3_ssa_cmm/simplify.cmx simplify.ml))
   (with-stderr-to
    backend_o3_ssa_linear.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -fdo-counters
     -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_ssa_linear/simplify.cmx simplify.ml))
   (with-stderr-to
    backend_o3_merge_blocks_cmm.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dcmm -color never -o backend_o3_merge_blocks_cmm/linear.cmx
     linear.ml))
   (with-stderr-to
    backend_o3_merge_blocks_linear.linear.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_merge_blocks_linear/linear.cmx linear.ml))
   (with-stderr-to
    backend_o3_merge_blocks_cmm.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dcmm -color never -o backend_o3_merge_blocks_cmm/cfg.cmx
     cfg.ml))
   (with-stderr-to
    backend_o3_merge_blocks_linear.cfg.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_merge_blocks_linear/cfg.cmx cfg.ml))
   (with-stderr-to
    backend_o3_merge_blocks_cmm.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dcmm -color never -o backend_o3_merge_blocks_cmm/to_cmm.cmx
     to_cmm.ml))
   (with-stderr-to
    backend_o3_merge_blocks_linear.to_cmm.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_merge_blocks_linear/to_cmm.cmx to_cmm.ml))
   (with-stderr-to
    backend_o3_merge_blocks_cmm.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dcmm -color never -o
     backend_o3_merge_blocks_cmm/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_merge_blocks_linear.to_cmm_reaper.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_merge_blocks_linear/to_cmm_reaper.cmx to_cmm_reaper.ml))
   (with-stderr-to
    backend_o3_merge_blocks_cmm.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dcmm -color never -o
     backend_o3_merge_blocks_cmm/simplify.cmx simplify.ml))
   (with-stderr-to
    backend_o3_merge_blocks_linear.simplify.cmx.dump
    (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata
     -fdo-counters -dlinear -dfdo-dropped-counters -color never -o
     backend_o3_merge_blocks_linear/simplify.cmx simplify.ml))
   (with-stdout-to
    backend.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} check backend_cmm.linear.cmx.dump
      backend_linear.linear.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_cmm.cfg.cmx.dump
      backend_linear.cfg.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_cmm.to_cmm.cmx.dump
      backend_linear.to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_cmm.to_cmm_reaper.cmx.dump backend_linear.to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_cmm.simplify.cmx.dump
      backend_linear.simplify.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_o3_cmm.linear.cmx.dump
      backend_o3_linear.linear.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_o3_cmm.cfg.cmx.dump
      backend_o3_linear.cfg.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_o3_cmm.to_cmm.cmx.dump
      backend_o3_linear.to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_cmm.to_cmm_reaper.cmx.dump
      backend_o3_linear.to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_cmm.simplify.cmx.dump backend_o3_linear.simplify.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_ssa_cmm.linear.cmx.dump backend_o3_ssa_linear.linear.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check backend_o3_ssa_cmm.cfg.cmx.dump
      backend_o3_ssa_linear.cfg.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_ssa_cmm.to_cmm.cmx.dump backend_o3_ssa_linear.to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_ssa_cmm.to_cmm_reaper.cmx.dump
      backend_o3_ssa_linear.to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_ssa_cmm.simplify.cmx.dump
      backend_o3_ssa_linear.simplify.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_merge_blocks_cmm.linear.cmx.dump
      backend_o3_merge_blocks_linear.linear.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_merge_blocks_cmm.cfg.cmx.dump
      backend_o3_merge_blocks_linear.cfg.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_merge_blocks_cmm.to_cmm.cmx.dump
      backend_o3_merge_blocks_linear.to_cmm.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_merge_blocks_cmm.to_cmm_reaper.cmx.dump
      backend_o3_merge_blocks_linear.to_cmm_reaper.cmx.dump)
     (run %{exe:tools/fdo_annotations.exe} check
      backend_o3_merge_blocks_cmm.simplify.cmx.dump
      backend_o3_merge_blocks_linear.simplify.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps backend.output backend.output.corrected)
 (action (diff backend.output backend.output.corrected)))

(rule
 (targets metadata.output.corrected)
 (deps actions.ml linear.ml cfg.ml to_cmm.ml simplify.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p metadata)
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     metadata.actions.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names
      -fdo-metadata-dropped-counters -dlinear -color never -o
      metadata/actions.cmx actions.ml)))
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     metadata.linear.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names
      -fdo-metadata-dropped-counters -dlinear -color never -o
      metadata/linear.cmx linear.ml)))
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     metadata.cfg.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names
      -fdo-metadata-dropped-counters -dlinear -color never -o metadata/cfg.cmx
      cfg.ml)))
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     metadata.to_cmm.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names
      -fdo-metadata-dropped-counters -dlinear -color never -o
      metadata/to_cmm.cmx to_cmm.ml)))
   (setenv
    OCAMLPARAM
    ""
    (with-stderr-to
     metadata.simplify.cmx.dump
     (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
      -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names
      -fdo-metadata-dropped-counters -dlinear -color never -o
      metadata/simplify.cmx simplify.ml)))
   (with-stdout-to
    metadata.output.corrected
    (progn
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -o metadata/actions.exe metadata/actions.cmx))
     (with-stdout-to
      metadata.actions.metadata
      (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/actions.exe))
     (run %{exe:tools/fdo_annotations.exe} compare-sets
      metadata.actions.cmx.dump metadata.actions.metadata)
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -o metadata/linear.exe metadata/linear.cmx))
     (with-stdout-to
      metadata.linear.metadata
      (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/linear.exe))
     (run %{exe:tools/fdo_annotations.exe} compare-sets metadata.linear.cmx.dump
      metadata.linear.metadata)
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -o metadata/cfg.exe metadata/cfg.cmx))
     (with-stdout-to
      metadata.cfg.metadata
      (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/cfg.exe))
     (run %{exe:tools/fdo_annotations.exe} compare-sets metadata.cfg.cmx.dump
      metadata.cfg.metadata)
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -o metadata/to_cmm.exe metadata/to_cmm.cmx))
     (with-stdout-to
      metadata.to_cmm.metadata
      (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary metadata/to_cmm.exe))
     (run %{exe:tools/fdo_annotations.exe} compare-sets metadata.to_cmm.cmx.dump
      metadata.to_cmm.metadata)
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -o metadata/simplify.exe metadata/simplify.cmx))
     (with-stdout-to
      metadata.simplify.metadata
      (run %{bin:oxcaml-fdo-decode} -dump-metadata -binary
       metadata/simplify.exe))
     (run %{exe:tools/fdo_annotations.exe} compare-sets
      metadata.simplify.cmx.dump metadata.simplify.metadata)
     (run cat metadata.actions.metadata))))))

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
 (targets decode_trace.output.corrected)
 (deps decode_trace_fold.ml decode_trace.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p decode_trace)
   (setenv
    OCAMLPARAM
    ""
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -color never -o decode_trace/decode_trace_fold.cmx
     decode_trace_fold.ml))
   (setenv
    OCAMLPARAM
    ""
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I decode_trace
     -color never -o decode_trace/decode_trace.cmx decode_trace.ml))
   (with-stdout-to
    decode_trace.output.corrected
    (progn
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o decode_trace/decode_trace.exe
       %{dep:tools/singlestep_profiler.o} decode_trace/decode_trace_fold.cmx
       decode_trace/decode_trace.cmx))
     (system "./decode_trace/decode_trace.exe decode_trace/decode_trace.lbr")
     (run %{bin:oxcaml-fdo-decode} -dump-trace -perf-script-output
      decode_trace/decode_trace.lbr -binary decode_trace/decode_trace.exe))))))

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
 (targets specialize.output.corrected)
 (deps specialize.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p specialize specialize/with_profile)
   (setenv
    OCAMLPARAM
    ""
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I specialize
     -color never -o specialize/specialize.cmx specialize.ml))
   (with-stdout-to
    specialize.output.corrected
    (progn
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o specialize/specialize.exe
       %{dep:tools/singlestep_profiler.o} specialize/specialize.cmx))
     (system "./specialize/specialize.exe specialize/specialize.lbr")
     (run %{bin:oxcaml-fdo-decode} -o specialize/specialize.fdo
      -perf-script-output specialize/specialize.lbr -binary
      specialize/specialize.exe)
     (run %{bin:oxcaml-fdo-decode} -dump specialize/specialize.fdo -binary
      specialize/specialize.exe)
     (setenv
      OCAMLPARAM
      ""
      (with-stderr-to
       specialize.with_profile.specialize.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile specialize/specialize.fdo
        -fdo-reorder-blocks -fdo-reorder-functions -dfdo -color never -o
        specialize/with_profile/specialize.cmx specialize.ml)))
     (run %{exe:tools/fdo_annotations.exe} renumber-blocks
      specialize.with_profile.specialize.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps specialize.output specialize.output.corrected)
 (action (diff specialize.output specialize.output.corrected)))

(rule
 (targets function_order.output.corrected)
 (deps specialize.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")
   %{bin-available:ld.lld}))
 (action
  (progn
   (run mkdir -p function_order function_order/with_profile)
   (setenv
    OCAMLPARAM
    ""
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I
     function_order -color never -o function_order/specialize.cmx specialize.ml))
   (with-stdout-to
    function_order.output.corrected
    (progn
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o function_order/specialize.exe
       %{dep:tools/singlestep_profiler.o} function_order/specialize.cmx))
     (system "./function_order/specialize.exe function_order/specialize.lbr")
     (run %{bin:oxcaml-fdo-decode} -o function_order/specialize.fdo
      -perf-script-output function_order/specialize.lbr -binary
      function_order/specialize.exe)
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -O3 -fdo-profile function_order/specialize.fdo
       -fdo-reorder-blocks -fdo-reorder-functions -color never -o
       function_order/with_profile/specialize.cmx specialize.ml))
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -ccopt -fuse-ld=lld -o
       function_order/specialize_lld.exe %{dep:tools/singlestep_profiler.o}
       function_order/with_profile/specialize.cmx))
     (system
      "nm -n --defined-only function_order/specialize_lld.exe | grep ' [tT] camlSpecialize' | cut -d' ' -f3"))))))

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
 (targets jump_table.output.corrected)
 (deps jump_table.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (run mkdir -p jump_table jump_table/with_profile)
   (setenv
    OCAMLPARAM
    ""
    (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
     -no-cfg-stack-checks -O3 -fdo-metadata -fdo-metadata-names -I jump_table
     -color never -o jump_table/jump_table.cmx jump_table.ml))
   (with-stdout-to
    jump_table.output.corrected
    (progn
     (setenv
      OCAMLPARAM
      ""
      (run %{bin:ocamlopt.opt} -disable-poll-insertion -fno-asan
       -no-cfg-stack-checks -ccopt -no-pie -o jump_table/jump_table.exe
       %{dep:tools/singlestep_profiler.o} jump_table/jump_table.cmx))
     (system "./jump_table/jump_table.exe jump_table/jump_table.lbr")
     (run %{bin:oxcaml-fdo-decode} -o jump_table/jump_table.fdo
      -perf-script-output jump_table/jump_table.lbr -binary
      jump_table/jump_table.exe)
     (run %{bin:oxcaml-fdo-decode} -dump jump_table/jump_table.fdo -binary
      jump_table/jump_table.exe)
     (setenv
      OCAMLPARAM
      ""
      (with-stderr-to
       jump_table.with_profile.jump_table.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile jump_table/jump_table.fdo
        -fdo-reorder-blocks -fdo-reorder-functions -dfdo -color never -o
        jump_table/with_profile/jump_table.cmx jump_table.ml)))
     (run %{exe:tools/fdo_annotations.exe} renumber-blocks
      jump_table.with_profile.jump_table.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps jump_table.output jump_table.output.corrected)
 (action (diff jump_table.output jump_table.output.corrected)))

(rule
 (targets hot_cold.output.corrected)
 (deps hot_cold.ml)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (action
  (progn
   (with-stdout-to
    hot_cold.output.corrected
    (progn
     (run %{exe:tools/fdo_annotations.exe} profile %{dep:hot_cold_profile.txt}
      hot_cold.fdo)
     (setenv
      OCAMLPARAM
      ""
      (with-stderr-to
       hot_cold.cmx.dump
       (run %{bin:ocamlopt.opt} -c -disable-poll-insertion -fno-asan
        -no-cfg-stack-checks -O3 -fdo-profile hot_cold.fdo -fdo-reorder-blocks
        -fdo-reorder-functions -dfdo -color never -o hot_cold.cmx hot_cold.ml)))
     (run %{exe:tools/fdo_annotations.exe} renumber-blocks hot_cold.cmx.dump))))))

(rule
 (alias runtest)
 (enabled_if
  (and
   (= %{context_name} "main")
   (= %{system} "linux")
   (= %{architecture} "amd64")))
 (deps hot_cold.output hot_cold.output.corrected)
 (action (diff hot_cold.output hot_cold.output.corrected)))

(rule
 (targets body_hash.default.without.code body_hash.default.with.code)
 (deps body_hash.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/body_hash.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/body_hash.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff body_hash.default.without.code body_hash.default.with.code)))

(rule
 (targets cfg.default.without.code cfg.default.with.code)
 (deps cfg.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o codegen_default_without/cfg.cmx
    cfg.ml)
   (with-stdout-to
    cfg.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/cfg.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/cfg.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff cfg.default.without.code cfg.default.with.code)))

(rule
 (targets function_ids.default.without.code function_ids.default.with.code)
 (deps function_ids.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/function_ids.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/function_ids.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff function_ids.default.without.code function_ids.default.with.code)))

(rule
 (targets instrumentation.default.without.code
  instrumentation.default.with.code)
 (deps instrumentation.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff instrumentation.default.without.code instrumentation.default.with.code)))

(rule
 (targets linear.default.without.code linear.default.with.code)
 (deps linear.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/linear.cmx linear.ml)
   (with-stdout-to
    linear.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/linear.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/linear.cmx linear.ml)
   (with-stdout-to
    linear.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/linear.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff linear.default.without.code linear.default.with.code)))

(rule
 (targets simplify.default.without.code simplify.default.with.code)
 (deps simplify.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/simplify.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/simplify.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff simplify.default.without.code simplify.default.with.code)))

(rule
 (targets to_cmm.default.without.code to_cmm.default.with.code)
 (deps to_cmm.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm.default.without.code to_cmm.default.with.code)))

(rule
 (targets to_cmm_probe.default.without.code to_cmm_probe.default.with.code)
 (deps to_cmm_probe.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm_probe.default.without.code to_cmm_probe.default.with.code)))

(rule
 (targets to_cmm_reaper.default.without.code to_cmm_reaper.default.with.code)
 (deps to_cmm_reaper.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_default_without codegen_default_with)
   (run %{bin:ocamlopt.opt} -c -color never -o
    codegen_default_without/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.default.without.code
    (pipe-stdout
     (run objdump -dr codegen_default_without/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -fdo-metadata -color never -o
    codegen_default_with/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.default.with.code
    (pipe-stdout
     (run objdump -dr codegen_default_with/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm_reaper.default.without.code to_cmm_reaper.default.with.code)))

(rule
 (targets body_hash.o3.without.code body_hash.o3.with.code)
 (deps body_hash.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/body_hash.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/body_hash.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff body_hash.o3.without.code body_hash.o3.with.code)))

(rule
 (targets cfg.o3.without.code cfg.o3.with.code)
 (deps cfg.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o codegen_o3_without/cfg.cmx
    cfg.ml)
   (with-stdout-to
    cfg.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/cfg.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/cfg.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff cfg.o3.without.code cfg.o3.with.code)))

(rule
 (targets function_ids.o3.without.code function_ids.o3.with.code)
 (deps function_ids.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/function_ids.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/function_ids.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff function_ids.o3.without.code function_ids.o3.with.code)))

(rule
 (targets instrumentation.o3.without.code instrumentation.o3.with.code)
 (deps instrumentation.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff instrumentation.o3.without.code instrumentation.o3.with.code)))

(rule
 (targets linear.o3.without.code linear.o3.with.code)
 (deps linear.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o codegen_o3_without/linear.cmx
    linear.ml)
   (with-stdout-to
    linear.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/linear.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/linear.cmx linear.ml)
   (with-stdout-to
    linear.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/linear.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff linear.o3.without.code linear.o3.with.code)))

(rule
 (targets simplify.o3.without.code simplify.o3.with.code)
 (deps simplify.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/simplify.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/simplify.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff simplify.o3.without.code simplify.o3.with.code)))

(rule
 (targets to_cmm.o3.without.code to_cmm.o3.with.code)
 (deps to_cmm.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o codegen_o3_without/to_cmm.cmx
    to_cmm.ml)
   (with-stdout-to
    to_cmm.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm.o3.without.code to_cmm.o3.with.code)))

(rule
 (targets to_cmm_probe.o3.without.code to_cmm_probe.o3.with.code)
 (deps to_cmm_probe.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm_probe.o3.without.code to_cmm_probe.o3.with.code)))

(rule
 (targets to_cmm_reaper.o3.without.code to_cmm_reaper.o3.with.code)
 (deps to_cmm_reaper.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_without codegen_o3_with)
   (run %{bin:ocamlopt.opt} -c -O3 -color never -o
    codegen_o3_without/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_without/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -fdo-metadata -color never -o
    codegen_o3_with/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_with/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm_reaper.o3.without.code to_cmm_reaper.o3.with.code)))

(rule
 (targets body_hash.ssa.without.code body_hash.ssa.with.code)
 (deps body_hash.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/body_hash.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/body_hash.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff body_hash.ssa.without.code body_hash.ssa.with.code)))

(rule
 (targets cfg.ssa.without.code cfg.ssa.with.code)
 (deps cfg.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/cfg.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/cfg.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff cfg.ssa.without.code cfg.ssa.with.code)))

(rule
 (targets function_ids.ssa.without.code function_ids.ssa.with.code)
 (deps function_ids.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/function_ids.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/function_ids.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff function_ids.ssa.without.code function_ids.ssa.with.code)))

(rule
 (targets instrumentation.ssa.without.code instrumentation.ssa.with.code)
 (deps instrumentation.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff instrumentation.ssa.without.code instrumentation.ssa.with.code)))

(rule
 (targets linear.ssa.without.code linear.ssa.with.code)
 (deps linear.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/linear.cmx linear.ml)
   (with-stdout-to
    linear.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/linear.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/linear.cmx linear.ml)
   (with-stdout-to
    linear.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/linear.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff linear.ssa.without.code linear.ssa.with.code)))

(rule
 (targets simplify.ssa.without.code simplify.ssa.with.code)
 (deps simplify.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/simplify.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/simplify.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff simplify.ssa.without.code simplify.ssa.with.code)))

(rule
 (targets to_cmm.ssa.without.code to_cmm.ssa.with.code)
 (deps to_cmm.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm.ssa.without.code to_cmm.ssa.with.code)))

(rule
 (targets to_cmm_probe.ssa.without.code to_cmm_probe.ssa.with.code)
 (deps to_cmm_probe.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm_probe.ssa.without.code to_cmm_probe.ssa.with.code)))

(rule
 (targets to_cmm_reaper.ssa.without.code to_cmm_reaper.ssa.with.code)
 (deps to_cmm_reaper.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_ssa_without codegen_ssa_with)
   (run %{bin:ocamlopt.opt} -c -use-ssa -color never -o
    codegen_ssa_without/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_without/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -use-ssa -fdo-metadata -color never -o
    codegen_ssa_with/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_ssa_with/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm_reaper.ssa.without.code to_cmm_reaper.ssa.with.code)))

(rule
 (targets body_hash.o3_ssa.without.code body_hash.o3_ssa.with.code)
 (deps body_hash.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/body_hash.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/body_hash.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff body_hash.o3_ssa.without.code body_hash.o3_ssa.with.code)))

(rule
 (targets cfg.o3_ssa.without.code cfg.o3_ssa.with.code)
 (deps cfg.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/cfg.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/cfg.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff cfg.o3_ssa.without.code cfg.o3_ssa.with.code)))

(rule
 (targets function_ids.o3_ssa.without.code function_ids.o3_ssa.with.code)
 (deps function_ids.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/function_ids.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/function_ids.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff function_ids.o3_ssa.without.code function_ids.o3_ssa.with.code)))

(rule
 (targets instrumentation.o3_ssa.without.code instrumentation.o3_ssa.with.code)
 (deps instrumentation.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff instrumentation.o3_ssa.without.code instrumentation.o3_ssa.with.code)))

(rule
 (targets linear.o3_ssa.without.code linear.o3_ssa.with.code)
 (deps linear.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/linear.cmx linear.ml)
   (with-stdout-to
    linear.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/linear.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/linear.cmx linear.ml)
   (with-stdout-to
    linear.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/linear.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff linear.o3_ssa.without.code linear.o3_ssa.with.code)))

(rule
 (targets simplify.o3_ssa.without.code simplify.o3_ssa.with.code)
 (deps simplify.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/simplify.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/simplify.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff simplify.o3_ssa.without.code simplify.o3_ssa.with.code)))

(rule
 (targets to_cmm.o3_ssa.without.code to_cmm.o3_ssa.with.code)
 (deps to_cmm.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm.o3_ssa.without.code to_cmm.o3_ssa.with.code)))

(rule
 (targets to_cmm_probe.o3_ssa.without.code to_cmm_probe.o3_ssa.with.code)
 (deps to_cmm_probe.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff to_cmm_probe.o3_ssa.without.code to_cmm_probe.o3_ssa.with.code)))

(rule
 (targets to_cmm_reaper.o3_ssa.without.code to_cmm_reaper.o3_ssa.with.code)
 (deps to_cmm_reaper.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_ssa_without codegen_o3_ssa_with)
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -color never -o
    codegen_o3_ssa_without/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3_ssa.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_without/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -use-ssa -fdo-metadata -color never -o
    codegen_o3_ssa_with/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3_ssa.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_ssa_with/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm_reaper.o3_ssa.without.code to_cmm_reaper.o3_ssa.with.code)))

(rule
 (targets body_hash.o3_merge_blocks.without.code
  body_hash.o3_merge_blocks.with.code)
 (deps body_hash.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/body_hash.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/body_hash.cmx body_hash.ml)
   (with-stdout-to
    body_hash.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/body_hash.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff body_hash.o3_merge_blocks.without.code
   body_hash.o3_merge_blocks.with.code)))

(rule
 (targets cfg.o3_merge_blocks.without.code cfg.o3_merge_blocks.with.code)
 (deps cfg.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/cfg.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/cfg.cmx cfg.ml)
   (with-stdout-to
    cfg.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/cfg.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action (diff cfg.o3_merge_blocks.without.code cfg.o3_merge_blocks.with.code)))

(rule
 (targets function_ids.o3_merge_blocks.without.code
  function_ids.o3_merge_blocks.with.code)
 (deps function_ids.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/function_ids.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/function_ids.cmx function_ids.ml)
   (with-stdout-to
    function_ids.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/function_ids.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff function_ids.o3_merge_blocks.without.code
   function_ids.o3_merge_blocks.with.code)))

(rule
 (targets instrumentation.o3_merge_blocks.without.code
  instrumentation.o3_merge_blocks.with.code)
 (deps instrumentation.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/instrumentation.cmx instrumentation.ml)
   (with-stdout-to
    instrumentation.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/instrumentation.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff instrumentation.o3_merge_blocks.without.code
   instrumentation.o3_merge_blocks.with.code)))

(rule
 (targets linear.o3_merge_blocks.without.code linear.o3_merge_blocks.with.code)
 (deps linear.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/linear.cmx linear.ml)
   (with-stdout-to
    linear.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/linear.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/linear.cmx linear.ml)
   (with-stdout-to
    linear.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/linear.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff linear.o3_merge_blocks.without.code linear.o3_merge_blocks.with.code)))

(rule
 (targets simplify.o3_merge_blocks.without.code
  simplify.o3_merge_blocks.with.code)
 (deps simplify.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/simplify.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/simplify.cmx simplify.ml)
   (with-stdout-to
    simplify.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/simplify.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff simplify.o3_merge_blocks.without.code
   simplify.o3_merge_blocks.with.code)))

(rule
 (targets to_cmm.o3_merge_blocks.without.code to_cmm.o3_merge_blocks.with.code)
 (deps to_cmm.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/to_cmm.cmx to_cmm.ml)
   (with-stdout-to
    to_cmm.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/to_cmm.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm.o3_merge_blocks.without.code to_cmm.o3_merge_blocks.with.code)))

(rule
 (targets to_cmm_probe.o3_merge_blocks.without.code
  to_cmm_probe.o3_merge_blocks.with.code)
 (deps to_cmm_probe.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/to_cmm_probe.cmx to_cmm_probe.ml)
   (with-stdout-to
    to_cmm_probe.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/to_cmm_probe.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm_probe.o3_merge_blocks.without.code
   to_cmm_probe.o3_merge_blocks.with.code)))

(rule
 (targets to_cmm_reaper.o3_merge_blocks.without.code
  to_cmm_reaper.o3_merge_blocks.with.code)
 (deps to_cmm_reaper.ml)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (progn
   (run mkdir -p codegen_o3_merge_blocks_without codegen_o3_merge_blocks_with)
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -color never -o
    codegen_o3_merge_blocks_without/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3_merge_blocks.without.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_without/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh})))
   (run %{bin:ocamlopt.opt} -c -O3 -cfg-merge-blocks -fdo-metadata -color never
    -o codegen_o3_merge_blocks_with/to_cmm_reaper.cmx to_cmm_reaper.ml)
   (with-stdout-to
    to_cmm_reaper.o3_merge_blocks.with.code
    (pipe-stdout
     (run objdump -dr codegen_o3_merge_blocks_with/to_cmm_reaper.o)
     (run %{dep:tools/filter_objdump.sh}))))))

(rule
 (alias runtest)
 (enabled_if (and (= %{context_name} "main") (= %{system} "linux")))
 (action
  (diff to_cmm_reaper.o3_merge_blocks.without.code
   to_cmm_reaper.o3_merge_blocks.with.code)))
