(rule
 (targets
  basic.js
  (dir basic.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/basic.cm-jsir-wasm}
   -o
   basic.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:basic.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/basic.cm-jsir-js}
     -o
     basic.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  env.js
  (dir env.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/env.cm-jsir-wasm}
   -o
   env.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:env.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/env.cm-jsir-js}
     -o
     env.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  toplevel.js
  (dir toplevel.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/toplevel.cm-jsir-wasm}
   -o
   toplevel.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:toplevel.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/toplevel.cm-jsir-js}
     -o
     toplevel.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  control.js
  (dir control.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/control.cm-jsir-wasm}
   -o
   control.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:control.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/control.cm-jsir-js}
     -o
     control.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  mixed.js
  (dir mixed.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/mixed.cm-jsir-wasm}
   -o
   mixed.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:mixed.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/mixed.cm-jsir-js}
     -o
     mixed.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/ua.cm-jsir-js}
     -o
     ua.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/ub.cm-jsir-js}
     -o
     ub.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  analysis.js
  (dir analysis.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/analysis.cm-jsir-wasm}
   -o
   analysis.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:analysis.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/analysis.cm-jsir-js}
     -o
     analysis.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  binding.js
  (dir binding.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/binding.cm-jsir-wasm}
   -o
   binding.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:binding.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/binding.cm-jsir-js}
     -o
     binding.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  nullary.js
  (dir nullary.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/nullary.cm-jsir-wasm}
   -o
   nullary.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:nullary.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/nullary.cm-jsir-js}
     -o
     nullary.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  numbers.js
  (dir numbers.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/numbers.cm-jsir-wasm}
   -o
   numbers.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:numbers.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/numbers.cm-jsir-js}
     -o
     numbers.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  projections.js
  (dir projections.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/projections.cm-jsir-wasm}
   -o
   projections.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:projections.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/projections.cm-jsir-js}
     -o
     projections.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  applications.js
  (dir applications.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/applications.cm-jsir-wasm}
   -o
   applications.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:applications.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/applications.cm-jsir-js}
     -o
     applications.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  effects.js
  (dir effects.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/effects.cm-jsir-wasm}
   -o
   effects.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:effects.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/effects.cm-jsir-js}
     -o
     effects.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  layouts.js
  (dir layouts.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/layouts.cm-jsir-wasm}
   -o
   layouts.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:layouts.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/layouts.cm-jsir-js}
     -o
     layouts.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  shared_slots.js
  (dir shared_slots.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/shared_slots.cm-jsir-wasm}
   -o
   shared_slots.js)))

(rule
 (alias check-flambda-closures)
 (action
  (run %{bin:node} %{dep:shared_slots.js})))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/shared_slots.cm-jsir-js}
     -o
     shared_slots.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))

(rule
 (targets
  failing.js
  (dir failing.assets))
 (action
  (run
   %{bin:wasm_of_ocaml}
   compile
   --enable=portable-int
   %{dep:wasm/failing.cm-jsir-wasm}
   -o
   failing.js)))

(rule
 (alias check-flambda-closures)
 (action
  (with-accepted-exit-codes
   2
   (run %{bin:node} %{dep:failing.js}))))

(rule
 (alias check-flambda-closures)
 (action
  (pipe-outputs
   (with-accepted-exit-codes
    1
    (run
     %{bin:js_of_ocaml}
     compile
     %{dep:js/failing.cm-jsir-js}
     -o
     failing.rejected.js))
   (run grep -q "explicit closure representation .* is not supported"))))
