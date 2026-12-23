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

(rule
 (targets function_ids.output.corrected)
 (deps function_ids.ml function_ids_edited.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   function_ids.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never function_ids.ml)
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never -o function_ids.edited.cmx
     function_ids_edited.ml)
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
  (with-stdout-to
   body_hash.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never body_hash.ml)
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never -o body_hash.edited.cmx
     body_hash_edited.ml)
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
 (targets instrumentation.output.corrected)
 (deps instrumentation.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   instrumentation.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after raw -color never instrumentation.ml)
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
  (with-stdout-to
   simplify.output.corrected
   (progn
    (run %{bin:ocamlopt.opt} -c -fdo-counters -fexpr-print-fdo-counters
     -fexpr-print-branch-annotations -dflambda-heavy-invariants
     -dfexpr-annot-after simplify -color never simplify.ml)
    (run %{exe:tools/fdo_annotations.exe} list simplify.simplify.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify.output simplify.output.corrected)
 (action (diff simplify.output simplify.output.corrected)))

(rule
 (targets simplify_o3_reaper.output.corrected)
 (deps simplify.ml)
 (enabled_if (= %{context_name} "main"))
 (action
  (with-stdout-to
   simplify_o3_reaper.output.corrected
   (progn
    (run mkdir -p o3_reaper)
    (run %{bin:ocamlopt.opt} -c -O3 -flambda2-reaper -no-reaper-local-fields
     -fdo-counters -fexpr-print-fdo-counters -fexpr-print-branch-annotations
     -dflambda-heavy-invariants -dfexpr-annot-after reaper -color never -o
     o3_reaper/simplify.cmx simplify.ml)
    (run %{exe:tools/fdo_annotations.exe} list o3_reaper/simplify.reaper.fl)))))

(rule
 (alias runtest)
 (enabled_if (= %{context_name} "main"))
 (deps simplify_o3_reaper.output simplify_o3_reaper.output.corrected)
 (action (diff simplify_o3_reaper.output simplify_o3_reaper.output.corrected)))
