open Merlin_workspace
open Test_helpers
open Expect_test_helpers_core

let read_file (module Io : Io.S) ~root path =
  let contents = Io.read_file (root ^/ path) in
  require_equal [%here] (module Base.String) contents path

let%expect_test "with_query captures registrations" =
  with_logging_io [ "a.ml" ] (fun ~root (module Io : Io.S) ->
      let file = root ^/ "a.ml" in
      Io.Scope.with_query ~name:"query" (fun () ->
          require [%here] (not (Io.is_file_covered file));
          require [%here] (Io.file_exists file);
          [%expect {| register: a.ml |}];
          require [%here] (Io.is_file_covered file);
          read_file (module Io) ~root "a.ml";
          [%expect {| |}]);
      [%expect {| deregister: a.ml |}])

let%expect_test "a persistent scope captures registrations when active" =
  with_logging_io [ "a.ml" ] (fun ~root (module Io : Io.S) ->
      let file = root ^/ "a.ml" in
      let scope = Io.Scope.Persistent.create ~name:"request" in
      Io.Scope.with_persistent scope (fun () ->
          require [%here] (Io.file_exists file));
      [%expect {| register: a.ml |}];
      require [%here] (not (Io.is_file_covered file));
      Io.Scope.with_persistent scope (fun () ->
          require [%here] (Io.is_file_covered file);
          read_file (module Io) ~root "a.ml");
      [%expect {| |}];
      Io.Scope.Persistent.release scope;
      [%expect {| deregister: a.ml |}])

let%expect_test "a typer scope registers correctly" =
  with_logging_io
    [ "visible/public.cmi";
      "visible/public.cmt";
      "hidden1/private1.cmi";
      "hidden1/private2.cmi";
      "hidden2/private3.cmi"
    ] (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let typer =
        Io.Scope.Typer.create ~name:"typer"
          ~visible_dirs:[ root ^/ "visible" ]
          ~hidden_dirs:[ root ^/ "hidden1"; root ^/ "hidden2" ]
      in
      [%expect {| |}];
      Io.Scope.with_typer typer (fun () ->
          (* The visible cmis are registered as soon as the scope is made
             active, as well as the listings of the entire load path. *)
          [%expect
            {|
            register:
              Listing hidden1/<merlin-files>
              Listing hidden2/<merlin-files>
              Listing visible/<merlin-files>
            register: visible/*.cmi
            |}];
          read_file "visible/public.cmi";
          [%expect {| |}];
          (* The first read in each hidden directory registers all its cmis. *)
          read_file "hidden1/private1.cmi";
          [%expect {| register: hidden1/*.cmi |}];
          read_file "hidden1/private2.cmi";
          [%expect {| |}];
          read_file "hidden2/private3.cmi";
          [%expect {| register: hidden2/*.cmi |}];
          (* The typer scope only captures cmis. *)
          read_file "visible/public.cmt";
          require [%here]
            (not (Io.is_file_covered (root ^/ "visible/public.cmt")));
          require_equal [%here]
            (module Base.Int)
            (Io.Scope.Stray.num_stray_reads ())
            1;
          [%expect {| register: visible/public.cmt |}]);
      [%expect {| |}];
      Io.Scope.Typer.release typer;
      [%expect
        {|
        deregister:
          hidden1/*.cmi
          hidden2/*.cmi
          visible/*.cmi
        deregister:
          Listing hidden1/<merlin-files>
          Listing hidden2/<merlin-files>
          Listing visible/<merlin-files>
        |}];
      Io.Scope.Stray.release_stray ();
      [%expect {| deregister: visible/public.cmt |}])

let%expect_test "the typer scope is prioritized over persistent for cmis" =
  (* Test that if both a typer and persistent scope is active, the typer scope
     is used for cmis and the persistent scope is used for everything else. *)
  let test ~outer =
    with_logging_io [ "obj/a.cmi"; "obj/b.cmi"; "obj/a.cmt"; "a.ml" ]
      (fun ~root (module Io : Io.S) ->
        let request = Io.Scope.Persistent.create ~name:"request" in
        let typer =
          Io.Scope.Typer.create ~name:"typer" ~visible_dirs:[] ~hidden_dirs:[]
        in
        let read () =
          let read_file = read_file (module Io) ~root in
          read_file "obj/a.cmi";
          read_file "obj/b.cmi";
          read_file "obj/a.cmt";
          read_file "a.ml";
          ignore (Io.dir_stats (root ^/ "obj") : Stats.t option)
        in
        (match outer with
        | `Persistent ->
          Io.Scope.with_persistent request (fun () ->
              Io.Scope.with_typer typer read)
        | `Typer ->
          Io.Scope.with_typer typer (fun () ->
              Io.Scope.with_persistent request read));
        [%expect
          {|
          register: obj/*.cmi
          register: obj/a.cmt
          register: a.ml
          register: Listing obj/<merlin-files>
          |}];
        Io.Scope.Persistent.release request;
        [%expect
          {|
          deregister:
            a.ml
            obj/a.cmt
          deregister: Listing obj/<merlin-files>
          |}];
        Io.Scope.Typer.release typer;
        [%expect {| deregister: obj/*.cmi |}])
  in
  (* Test with both the persistent being made active first and the typer being
     made active first. *)
  test ~outer:`Persistent;
  test ~outer:`Typer

let%expect_test "the typer scope is prioritized over query for cmis" =
  with_logging_io [ "visible/a.cmi"; "obj/b.cmi"; "obj/b.cmt" ]
    (fun ~root (module Io : Io.S) ->
      let typer =
        Io.Scope.Typer.create ~name:"typer"
          ~visible_dirs:[ root ^/ "visible" ]
          ~hidden_dirs:[]
      in
      let read_file = read_file (module Io) ~root in
      Io.Scope.with_typer typer (fun () ->
          [%expect
            {|
            register: Listing visible/<merlin-files>
            register: visible/*.cmi
            |}];
          let query name =
            Io.Scope.with_query ~name (fun () ->
                read_file "visible/a.cmi";
                read_file "obj/b.cmi";
                read_file "obj/b.cmt")
          in
          query "first";
          [%expect
            {|
            register: obj/*.cmi
            register: obj/b.cmt
            deregister: obj/b.cmt
            |}];
          query "second";
          [%expect
            {|
            register: obj/b.cmt
            deregister: obj/b.cmt
            |}]);
      [%expect {| |}];
      Io.Scope.Typer.release typer;
      [%expect
        {|
        deregister:
          obj/*.cmi
          visible/*.cmi
        deregister: Listing visible/<merlin-files>
        |}])

let%expect_test
    "don't re-register if a target is already registered in another scope" =
  with_logging_io
    [ "visible1/public1.cmi";
      "visible2/public2.cmi";
      "hidden1/private1.cmi";
      "hidden1/private1b.cmi";
      "hidden2/private2.cmi"
    ] (fun ~root (module Io : Io.S) ->
      (* CR lstevenson: these should prob get inlined *)
      let visible1 = root ^/ "visible1" in
      let visible2 = root ^/ "visible2" in
      let hidden1 = root ^/ "hidden1" in
      let hidden2 = root ^/ "hidden2" in
      let read path =
        ignore (Io.dir_entries (root ^/ Filename.dirname path) : string list);
        read_file (module Io) ~root path
      in
      let request = Io.Scope.Persistent.create ~name:"request" in
      let typer =
        Io.Scope.Typer.create ~name:"typer" ~visible_dirs:[ visible1; visible2 ]
          ~hidden_dirs:[ hidden1; hidden2 ]
      in
      Io.Scope.with_persistent request (fun () ->
          read "visible1/public1.cmi";
          read "hidden1/private1.cmi";
          [%expect
            {|
            register: Listing visible1/<merlin-files>
            register: visible1/public1.cmi
            register: Listing hidden1/<merlin-files>
            register: hidden1/private1.cmi
            |}];
          Io.Scope.with_typer typer (fun () ->
              (* The outer scope already registered some of the listings, but
                 the visible deps need to get re-registered since they're
                 registered on a per-directory basis. *)
              [%expect
                {|
                register:
                  Listing hidden2/<merlin-files>
                  Listing visible2/<merlin-files>
                register:
                  visible1/*.cmi
                  visible2/*.cmi
                |}];
              (* These files are already registered, so no need to re-register. *)
              read "visible1/public1.cmi";
              read "hidden1/private1.cmi";
              read "visible2/public2.cmi";
              [%expect {| |}];
              (* These files need to get registered. *)
              read "hidden1/private1b.cmi";
              read "hidden2/private2.cmi";
              [%expect
                {|
                register: hidden1/*.cmi
                register: hidden2/*.cmi
                |}]));
      Io.Scope.Typer.release typer;
      [%expect
        {|
        deregister:
          hidden1/*.cmi
          hidden2/*.cmi
          visible1/*.cmi
          visible2/*.cmi
        deregister:
          Listing hidden2/<merlin-files>
          Listing visible2/<merlin-files>
        |}];
      Io.Scope.Persistent.release request;
      [%expect
        {|
        deregister:
          hidden1/private1.cmi
          visible1/public1.cmi
        deregister:
          Listing hidden1/<merlin-files>
          Listing visible1/<merlin-files>
        |}])

let%expect_test "with_query reuses the active scope" =
  with_logging_io [ "a.ml"; "b.ml" ] (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let test () =
        read_file "a.ml";
        [%expect {| register: a.ml |}];
        Io.Scope.with_query ~name:"inner" (fun () ->
            require [%here] (Io.is_file_covered (root ^/ "a.ml"));
            read_file "a.ml";
            read_file "b.ml";
            [%expect {| register: b.ml |}]);
        [%expect {| |}]
      in
      Io.Scope.with_query ~name:"outer" test;
      [%expect {|
        deregister:
          a.ml
          b.ml
        |}];
      let outer = Io.Scope.Persistent.create ~name:"outer" in
      Io.Scope.with_persistent outer test;
      [%expect {| |}];
      Io.Scope.Persistent.release outer;
      [%expect {|
        deregister:
          a.ml
          b.ml
        |}])

let%expect_test "with_persistent temporarily replaces the active scope" =
  with_logging_io [ "a.ml"; "b.ml" ] (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let test () =
        read_file "a.ml";
        [%expect {| register: a.ml |}];
        let inner = Io.Scope.Persistent.create ~name:"inner" in
        Io.Scope.with_persistent inner (fun () ->
            (* A is not covered by the active scope, but its registration from
               the outer scope is reused. *)
            require [%here] (not (Io.is_file_covered (root ^/ "a.ml")));
            read_file "a.ml";
            read_file "b.ml";
            [%expect {| register: b.ml |}]);

        require [%here] (Io.is_file_covered (root ^/ "a.ml"));
        Io.Scope.Persistent.release inner;
        [%expect {| deregister: b.ml |}]
      in
      Io.Scope.with_query ~name:"outer" test;
      [%expect {| deregister: a.ml |}];
      let outer = Io.Scope.Persistent.create ~name:"outer" in
      Io.Scope.with_persistent outer test;
      [%expect {| |}];
      Io.Scope.Persistent.release outer;
      [%expect {| deregister: a.ml |}])

let%expect_test "two typer scopes share one registration per target" =
  with_logging_io [ "visible/public.cmi"; "hidden/private.cmi" ]
    (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let create name =
        Io.Scope.Typer.create ~name
          ~visible_dirs:[ root ^/ "visible" ]
          ~hidden_dirs:[ root ^/ "hidden" ]
      in
      let first = create "first" in
      let second = create "second" in
      Io.Scope.with_typer first (fun () -> read_file "hidden/private.cmi");
      [%expect
        {|
        register:
          Listing hidden/<merlin-files>
          Listing visible/<merlin-files>
        register: visible/*.cmi
        register: hidden/*.cmi
        |}];
      Io.Scope.with_typer second (fun () -> read_file "hidden/private.cmi");
      [%expect {| |}];
      Io.Scope.Typer.release first;
      [%expect {| |}];
      Io.Scope.with_typer second (fun () ->
          read_file "visible/public.cmi";
          read_file "hidden/private.cmi");
      [%expect {| |}];
      Io.Scope.Typer.release second;
      [%expect
        {|
        deregister:
          hidden/*.cmi
          visible/*.cmi
        deregister:
          Listing hidden/<merlin-files>
          Listing visible/<merlin-files>
        |}])

let%expect_test "releasing an active persistent scope defers deregistration" =
  with_logging_io [ "a.ml"; "b.ml" ] (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let scope = Io.Scope.Persistent.create ~name:"request" in
      Io.Scope.with_persistent scope (fun () ->
          read_file "a.ml";
          [%expect {| register: a.ml |}];
          Io.Scope.Persistent.release scope;
          [%expect {| |}];
          read_file "a.ml";
          read_file "b.ml";
          [%expect {| register: b.ml |}]);
      [%expect {|
        deregister:
          a.ml
          b.ml
        |}])

let%expect_test "releasing an active typer scope defers deregistration" =
  with_logging_io [ "visible/a.cmi"; "hidden/b.cmi" ]
    (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let typer =
        Io.Scope.Typer.create ~name:"typer"
          ~visible_dirs:[ root ^/ "visible" ]
          ~hidden_dirs:[ root ^/ "hidden" ]
      in
      [%expect {| |}];
      Io.Scope.with_typer typer (fun () ->
          [%expect
            {|
            register:
              Listing hidden/<merlin-files>
              Listing visible/<merlin-files>
            register: visible/*.cmi
            |}];
          Io.Scope.Typer.release typer;
          read_file "visible/a.cmi";
          [%expect {| |}]);
      [%expect
        {|
        deregister: visible/*.cmi
        deregister:
          Listing hidden/<merlin-files>
          Listing visible/<merlin-files>
        |}];
      (* If a released typer scope is made active again, everything gets
         deregistered once it is not active anymore. *)
      Io.Scope.with_typer typer (fun () ->
          [%expect
            {|
            register:
              Listing hidden/<merlin-files>
              Listing visible/<merlin-files>
            register: visible/*.cmi
            |}];
          read_file "hidden/b.cmi";
          [%expect {| register: hidden/*.cmi |}]);
      [%expect
        {|
        deregister:
          hidden/*.cmi
          visible/*.cmi
        deregister:
          Listing hidden/<merlin-files>
          Listing visible/<merlin-files>
        |}];
      Io.Scope.Typer.release typer;
      [%expect {| |}])

(** [in_thread f] runs [f] in another thread and waits for it to finish. Unlike
    [Thread.join (Thread.create f ())], it captures and re-raises any errors
    raised by [f]. *)
let in_thread f =
  let error = ref None in
  let run () =
    try f () with exn -> error := Some (exn, Printexc.get_raw_backtrace ())
  in
  Thread.join (Thread.create run ());
  match !error with
  | None -> ()
  | Some (exn, bt) -> Printexc.raise_with_backtrace exn bt

let%expect_test
    "scopes don't remain active across threads, but registrations are shared" =
  with_logging_io [ "main.ml"; "lib/a.cmi"; "lib/b.cmi" ]
    (fun ~root (module Io : Io.S) ->
      let read_file = read_file (module Io) ~root in
      let typer =
        Io.Scope.Typer.create ~name:"typer"
          ~visible_dirs:[ root ^/ "lib" ]
          ~hidden_dirs:[]
      in
      let worker = Io.Scope.Persistent.create ~name:"worker" in
      Io.Scope.with_query ~name:"main" (fun () ->
          read_file "main.ml";
          Io.Scope.with_typer typer (fun () ->
              [%expect
                {|
                register: main.ml
                register: Listing lib/<merlin-files>
                register: lib/*.cmi
                |}];
              in_thread (fun () ->
                  (* Niether main.ml nor lib/a.cmi is already covered in the
                     active scope. The registration for main.ml is still
                     re-used, but a fresh registration is made for lib/a.cmi
                     since the pre-existing registration is for lib/*.cmi, not
                     just lib/a.cmi. *)
                  Io.Scope.with_persistent worker (fun () ->
                      require [%here]
                        (not (Io.is_file_covered (root ^/ "main.ml")));
                      require [%here]
                        (not (Io.is_file_covered (root ^/ "lib/a.cmi")));
                      read_file "main.ml";
                      read_file "lib/a.cmi");
                  [%expect {| register: lib/a.cmi |}]));
          [%expect {| |}];
          Io.Scope.Persistent.release worker;
          [%expect {| deregister: lib/a.cmi |}]);
      [%expect {| deregister: main.ml |}];
      Io.Scope.Typer.release typer;
      [%expect
        {|
        deregister: lib/*.cmi
        deregister: Listing lib/<merlin-files>
        |}])

let%expect_test "release waits for the last thread using the request" =
  with_logging_io [ "a.ml"; "b.ml" ] (fun ~root (module Io : Io.S) ->
      let request = Io.Scope.Persistent.create ~name:"request" in
      let read_file = read_file (module Io) ~root in
      Io.Scope.with_persistent request (fun () ->
          read_file "a.ml";
          [%expect {| register: a.ml |}];
          in_thread (fun () ->
              Io.Scope.with_persistent request (fun () ->
                  Io.Scope.with_query ~name:"pipeline" (fun () ->
                      require [%here] (Io.is_file_covered (root ^/ "a.ml"));
                      read_file "b.ml";
                      [%expect {| register: b.ml |}]);
                  (* A third thread cancels the request while both hold it. *)
                  in_thread (fun () -> Io.Scope.Persistent.release request)));
          read_file "b.ml";
          [%expect {| |}]);
      [%expect {|
        deregister:
          a.ml
          b.ml
        |}];
      require [%here] (List.is_empty (Io.Scope.live_scopes ())))

let%expect_test "file and directory stats use appropriate targets" =
  with_logging_io [ "other/c.ml" ] (fun ~root (module Io : Io.S) ->
      let dir = root ^/ "other" in
      let file = dir ^/ "c.ml" in
      Io.Scope.with_query ~name:"query" (fun () ->
          require [%here] (Option.is_some (Io.dir_stats dir));
          require [%here] (Option.is_none (Io.file_stats dir));
          require [%here] (Option.is_some (Io.file_stats file));
          require [%here] (Option.is_none (Io.dir_stats file));
          [%expect
            {|
            register: Listing other/<merlin-files>
            register: other
            register: other/c.ml
            register: Listing other/c.ml/<merlin-files>
            |}]);
      [%expect
        {|
        deregister:
          other
          other/c.ml
        deregister:
          Listing other/<merlin-files>
          Listing other/c.ml/<merlin-files>
        |}])

let%expect_test "the implementation can only be replaced before it is used" =
  (* Make a fresh [Io] module since other tests use the global one. *)
  let module Dispatch = Io.Dispatch (Io.Make (Local_disk)) () in
  let fresh () : (module Io.S) = (module Io.Make (Local_disk)) in
  Dispatch.set_implementation (fresh ());
  require [%here] (not (Dispatch.has_been_used ()));
  Dispatch.Scope.with_query ~name:"query" (fun () -> ());
  require [%here] (Dispatch.has_been_used ());
  show_raise (fun () -> Dispatch.set_implementation (fresh ()));
  [%expect
    {|
    (raised (Failure "Io.set_implementation: the current implementation was used"))
    |}]
