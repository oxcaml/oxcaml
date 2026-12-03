(* TEST
 flags += " -w -53 -legacy-mode-syntax";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modes/partial_application_modes.ml, an expect test. *)

(* Partially applying a function captures its first arguments, so the
   resulting closure has their modes. *)

let f : 'a -> ('b -> unit) @ portable = fun x y -> ()
[%%expect.error {|
File "_", line 1, characters 40-53:
Error: This function when partially applied returns a value which is nonportable,
       but expected to be portable.
|}]


(* A local function applied to labelled arguments only: the omitted
   unlabelled parameter is named "_" in the hint. *)
let nolabel () =
  let foo : local_ string -> (b:local_ string -> (c:int -> unit)) =
    fun a -> fun[@curry] ~b -> fun[@curry] ~c -> ()
  in
  let bar = local_ foo ~b:"hello" in
  bar "world"
[%%expect.warn {|
File "_", line 4, characters 6-9:
Warning 26 [unused-var]: unused variable bar.
|}]
[%%expect.error {|
File "_", line 4, characters 19-33:
Error: This application is complete, but surplus arguments were provided afterwards.
       When passing or calling local values, extra arguments are passed in a separate application.
Hint: Try splitting the application in two. The arguments that come
after _ in the function's type should be applied separately.
|}]

