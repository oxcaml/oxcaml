open Merlin_workspace
open Test_helpers
open Expect_test_helpers_core

(* This file tests that [Self_check] actually tests what it claims to. *)

let check_and_report ~root io =
  match Self_check.check io with
  | Ok () -> print_endline "Ok"
  | Error { num_stray_reads; first_stray_reads; leaked_scopes } ->
    print_endline "Error";
    Printf.printf "Stray reads: %d\n" num_stray_reads;
    List.iter
      (fun path -> print_endline (relative_path ~root path))
      first_stray_reads;
    print_scopes leaked_scopes

let%expect_test "a stray read succeeds but is reported" =
  with_logging_io [ "a.ml" ] (fun ~root (module Io : Io.S) ->
      print_endline (Io.read_file (root ^/ "a.ml"));
      [%expect {|
        register: a.ml
        a.ml
        |}];
      check_and_report ~root (module Io);
      [%expect
        {|
        deregister: a.ml
        Error
        Stray reads: 1
        a.ml
        |}])

let%expect_test "unreleased scopes are reported" =
  with_files [ "visible/b.cmi" ] (fun ~root ->
      let module Io = Io.Make (Self_check.Checked_backend (Local_disk)) in
      let typer =
        Io.Scope.Typer.create ~name:"x.ml"
          ~visible_dirs:[ root ^/ "visible" ]
          ~hidden_dirs:[]
      in
      Io.Scope.with_typer typer (fun () ->
          Io.Scope.with_query ~name:"query" (fun () ->
              print_endline (Io.read_file (root ^/ "visible/b.cmi"));
              [%expect {| visible/b.cmi |}];
              check_and_report ~root (module Io);
              [%expect {| Ok |}]));
      check_and_report ~root (module Io);
      [%expect
        {|
        Error
        Stray reads: 0
        "x.ml": 2 registrations
        |}];
      Io.Scope.Typer.release typer;
      check_and_report ~root (module Io);
      [%expect {| Ok |}])

let%expect_test "a duplicate registration raises an error" =
  let module Backend = Self_check.Checked_backend (Local_disk) in
  let target = Target.File (Path.of_string "/a") in
  show_raise (fun () -> Backend.register [ target; target ]);
  [%expect {| (raised (Failure "Duplicate registration: /a")) |}];
  let tokens = Backend.register [ target ] in
  show_raise (fun () -> Backend.register [ target ]);
  [%expect {| (raised (Failure "Duplicate registration: /a")) |}];
  Backend.deregister tokens

let%expect_test "reads and deregistrations are rejected after deregistration" =
  let module Backend = Self_check.Checked_backend (Local_disk) in
  let target = Target.File (Path.of_string "/a") in
  let (File artifact as token) = List.hd (Backend.register [ target ]) in
  Backend.deregister [ token ];
  let check_ended () =
    show_raise (fun () -> Backend.Artifact.stats artifact);
    [%expect {| (raised (Failure "Registration has ended: /a")) |}];
    show_raise (fun () -> Backend.deregister [ token ]);
    [%expect {| (raised (Failure "Registration has ended: /a")) |}]
  in
  check_ended ();
  (* Re-registering doesn't make the old token valid. *)
  let tokens = Backend.register [ target ] in
  check_ended ();
  Backend.deregister tokens
