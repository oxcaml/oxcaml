open Merlin_workspace
open Expect_test_helpers_core

let%expect_test "paths are normalized lexically" =
  let cwd = Path.of_string "/a" in
  let test path = print_endline (Path.to_string (Path.of_string ~cwd path)) in
  test "/a/b/c";
  [%expect {| /a/b/c |}];
  test "b/c";
  [%expect {| /a/b/c |}];
  test "/a/b/../c";
  [%expect {| /a/c |}];
  test "/a//b/./c/";
  [%expect {| /a/b/c |}];
  test "/../a";
  [%expect {| /a |}];
  test "/";
  [%expect {| / |}];
  test "b/../c";
  [%expect {| /a/c |}];
  test "";
  [%expect {| /a |}]

let%expect_test "basename and dirname" =
  let test path =
    let path = Path.of_string path in
    Printf.printf "basename %S, dirname %S\n"
      (Path.Part.to_string (Path.basename path))
      (Path.to_string (Path.dirname path))
  in
  test "/a/b";
  [%expect {| basename "b", dirname "/a" |}];
  test "/";
  [%expect {| basename ".", dirname "/" |}];
  test "/a/b/c";
  [%expect {| basename "c", dirname "/a/b" |}];
  test "/a/b.foo";
  [%expect {| basename "b.foo", dirname "/a" |}]

let%expect_test "concat normalizes . and .." =
  let test dir name =
    let file_name = Path.Part.of_string name in
    let path = Path.concat (Path.of_string dir) ~file_name in
    print_endline (Path.to_string path)
  in
  test "/a" "b";
  [%expect {| /a/b |}];
  test "/a" ".";
  [%expect {| /a |}];
  test "/a" "..";
  [%expect {| / |}];
  test "/" "..";
  [%expect {| / |}]

let%expect_test "compare orders paths by component" =
  [ "/a-b"; "/a/c"; "/"; "/a/b"; "/a"; "/ab/b"; "/b/a"; "/aa/b" ]
  |> List.map Path.of_string |> List.sort Path.compare
  |> List.iter (fun path -> print_endline (Path.to_string path));
  [%expect
    {|
    /
    /a
    /a/b
    /a/c
    /a-b
    /aa/b
    /ab/b
    /b/a
    |}]

let%expect_test "extension is the part after the last dot" =
  let test name =
    match Path.Part.extension (Path.Part.of_string name) with
    | None -> print_endline "no extension"
    | Some ext -> Printf.printf "%S\n" ext
  in
  test "dune";
  [%expect {| no extension |}];
  test ".cmi";
  [%expect {| "cmi" |}];
  test "x.";
  [%expect {| "" |}];
  test "x.y.ml";
  [%expect {| "ml" |}]

let%expect_test "invalid paths and components" =
  show_raise (fun () -> Path.of_string "/a\000b");
  [%expect {| (raised (Invalid_argument Path.of_string)) |}];
  let test name = show_raise (fun () -> Path.Part.of_string name) in
  test "";
  [%expect {| (raised (Invalid_argument Path.Part.of_string)) |}];
  test "a/b";
  [%expect {| (raised (Invalid_argument Path.Part.of_string)) |}];
  test "a\000b";
  [%expect {| (raised (Invalid_argument Path.Part.of_string)) |}]
