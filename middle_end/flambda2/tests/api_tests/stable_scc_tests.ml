module SCC = Strongly_connected_components.Make (Numbers.Int)

let equal_component (component1 : SCC.component) (component2 : SCC.component) =
  match component1, component2 with
  | No_loop index1, No_loop index2 -> Numbers.Int.equal index1 index2
  | Has_loop indices1, Has_loop indices2 ->
    List.equal Numbers.Int.equal indices1 indices2
  | (No_loop _ | Has_loop _), _ -> false

let print_dep_graph ppf l =
  Format.fprintf ppf "@[<v>%a@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_space (fun ppf (i, deps) ->
         Format.fprintf ppf "@[%d ->@ {@ @[%a@ @]}@]" i
           (Format.pp_print_list
              ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ")
              Numbers.Int.print)
           (Numbers.Int.Set.to_list deps)))
    l

let print_components ppf l =
  Format.pp_print_list
    (fun ppf (component : SCC.component) ->
      match component with
      | Has_loop indices ->
        Format.fprintf ppf "@[<2>[%a]@]."
          (Format.pp_print_list
             ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ")
             Format.pp_print_int)
          indices
      | No_loop index -> Format.printf "%d." index)
    ppf l

let assert_stable_scc name graph expected =
  let expected = List.concat expected in
  let graph =
    List.map (fun (i, deps) -> i, Numbers.Int.Set.of_list deps) graph
  in
  let components =
    SCC.stable_connected_components_sorted_from_roots_to_leaf graph
  in
  let actual = Array.to_list components in
  let ok = List.equal equal_component expected actual in
  Format.printf "@[<v 2>@[<h>%s: %s@]" name (if ok then "PASSED" else "FAILED");
  if not ok
  then (
    Format.printf "@ @[<v 2>For graph:@ @[%a@]@]" print_dep_graph graph;
    Format.printf "@ @[<v 2>Expected:@ @[<v>%a@]@]" print_components expected;
    Format.printf "@ @[<v 2>Actual:@ @[<v>%a@]@]" print_components actual);
  Format.printf "@]@."

let loop indices = [SCC.Has_loop indices]

let components indices = List.map (fun index -> SCC.No_loop index) indices

let () =
  assert_stable_scc "linear no deps"
    [0, []; 1, []; 2, []; 3, []]
    [components [0; 1; 2; 3]]

let () =
  assert_stable_scc "reverse linear no deps"
    [3, []; 2, []; 1, []; 0, []]
    [components [3; 2; 1; 0]]

let () =
  let deps = [0; 1; 2; 3] in
  assert_stable_scc "single component"
    [0, deps; 1, deps; 2, deps; 3, deps]
    [loop [0; 1; 2; 3]]

let () =
  let deps = [0; 1; 2; 3] in
  assert_stable_scc "reverse single component"
    [3, deps; 2, deps; 1, deps; 0, deps]
    [loop [3; 2; 1; 0]]

let () =
  assert_stable_scc "single split component"
    [0, [1]; 1, [2]; 2, [3]; 3, [0]]
    [loop [0; 1; 2; 3]]

let () =
  assert_stable_scc "out-of-order single split component"
    [0, [3]; 1, [2]; 2, [0]; 3, [1]]
    [loop [0; 1; 2; 3]]

let () =
  assert_stable_scc "already sorted"
    [0, []; 1, [2]; 2, [1]; 3, []]
    [components [0]; loop [1; 2]; components [3]]

let () =
  assert_stable_scc "dependency chain"
    [0, [1]; 1, [2]; 2, [3]; 3, []]
    [components [0; 1; 2; 3]]

let () =
  assert_stable_scc "reverse dependency chain"
    [0, []; 1, [0]; 2, [1]; 3, [2]]
    [components [3; 2; 1; 0]]

let () =
  assert_stable_scc "reverse sorted"
    [0, []; 1, [2]; 2, [0; 1]; 3, [1]]
    [components [3]; loop [1; 2]; components [0]]
