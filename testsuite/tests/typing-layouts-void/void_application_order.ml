(* TEST
 reference = "${test_source_directory}/void_application_order.reference";
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   flags = "-Oclassic";
   native;
 }{
   flags = "-O3";
   native;
 }{
   bytecode;
 }
*)

(* Partial applications and over-applications of functions with void
   parameters, through call sites that do not know the function they call. A
   void argument is not passed at runtime, but it still counts as an argument:
   the function must only run once it has received all of them. *)

type void : void

external void : unit -> void = "%unbox_unit"

let say = print_string

let test name fs calls =
  List.iteri
    (fun i f ->
      List.iter
        (fun (call_name, call) ->
          Printf.printf "%s.%d %s: " name i call_name;
          let result = call f in
          Printf.printf " => %d\n" result)
        calls)
    fs

(* Two void parameters *)

let () =
  test "void_void"
    [ (fun (_ : void) (_ : void) ->
        say "body";
        1);
      (fun (_ : void) ->
        say "first ";
        fun (_ : void) ->
          say "body";
          2) ]
    [ ("full", fun f -> f (void ()) (void ()));
      ( "partial",
        fun f ->
          let p = f (void ()) in
          say "partial ";
          p (void ()) ) ]

(* A void parameter after a non-void one *)

let () =
  test "int_void"
    [ (fun x (_ : void) ->
        say "body";
        x);
      (fun x ->
        say "first ";
        fun (_ : void) ->
          say "body";
          x + 1) ]
    [ ("full", fun f -> f 10 (void ()));
      ( "partial",
        fun f ->
          let p = f 10 in
          say "partial ";
          p (void ()) ) ]

(* A void parameter before a non-void one *)

let () =
  test "void_int"
    [ (fun (_ : void) x ->
        say "body";
        x);
      (fun (_ : void) ->
        say "first ";
        fun x ->
          say "body";
          x + 1) ]
    [ ("full", fun f -> f (void ()) 10);
      ( "partial",
        fun f ->
          let p = f (void ()) in
          say "partial ";
          p 10 ) ]

(* A single void parameter *)

let () =
  test "void"
    [ (fun (_ : void) ->
        say "body";
        1) ]
    [("full", fun f -> f (void ()))]

(* A void parameter between non-void ones *)

let () =
  test "int_void_int"
    [ (fun x (_ : void) y ->
        say "body";
        x + y);
      (fun x ->
        say "first ";
        fun (_ : void) y ->
          say "body";
          x + y + 1);
      (fun x (_ : void) ->
        say "second ";
        fun y ->
          say "body";
          x + y + 2);
      (fun x ->
        say "first ";
        fun (_ : void) ->
          say "second ";
          fun y ->
            say "body";
            x + y + 3) ]
    [ ("full", fun f -> f 10 (void ()) 20);
      ( "partial 1",
        fun f ->
          let p = f 10 in
          say "partial ";
          p (void ()) 20 );
      ( "partial 2",
        fun f ->
          let p = f 10 (void ()) in
          say "partial ";
          p 20 );
      ( "partial 1 1",
        fun f ->
          let p = f 10 in
          say "partial ";
          let q = p (void ()) in
          say "partial ";
          q 20 ) ]

(* Unboxed products: a product of voids is void, a product with a non-void
   component is not *)

let () =
  test "voids_mixed"
    [ (fun (#(_, _) : #(void * void)) (#(x, _) : #(int * void)) ->
        say "body";
        x);
      (fun (#(_, _) : #(void * void)) ->
        say "first ";
        fun (#(x, _) : #(int * void)) ->
          say "body";
          x + 1) ]
    [ ("full", fun f -> f #(void (), void ()) #(10, void ()));
      ( "partial",
        fun f ->
          let p = f #(void (), void ()) in
          say "partial ";
          p #(10, void ()) ) ]

(* Calls to known functions *)

let[@inline never] known_void_void (_ : void) (_ : void) =
  say "body";
  1

let[@inline never] known_int_void x (_ : void) =
  say "body";
  x

let () =
  say "known void_void full: ";
  Printf.printf " => %d\n" (known_void_void (void ()) (void ()));
  say "known void_void partial: ";
  let p = known_void_void (void ()) in
  say "partial ";
  Printf.printf " => %d\n" (p (void ()));
  say "known int_void full: ";
  Printf.printf " => %d\n" (known_int_void 10 (void ()));
  say "known int_void partial: ";
  let p = known_int_void 10 in
  say "partial ";
  Printf.printf " => %d\n" (p (void ()))

(* Methods *)

let obj =
  object
    method void_void (_ : void) (_ : void) =
      say "body";
      1

    method int_void x (_ : void) =
      say "body";
      x
  end

let () =
  say "method void_void full: ";
  Printf.printf " => %d\n" (obj#void_void (void ()) (void ()));
  say "method void_void partial: ";
  let p = obj#void_void (void ()) in
  say "partial ";
  Printf.printf " => %d\n" (p (void ()));
  say "method int_void full: ";
  Printf.printf " => %d\n" (obj#int_void 10 (void ()));
  say "method int_void partial: ";
  let p = obj#int_void 10 in
  say "partial ";
  Printf.printf " => %d\n" (p (void ()))
