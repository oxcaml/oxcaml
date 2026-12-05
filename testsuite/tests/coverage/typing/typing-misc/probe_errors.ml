(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/probe_errors.ml, an expect test. *)

(* Probe names are limited to 100 characters (a warning) and may only
   contain alphanumeric characters and underscores. [%probe_is_enabled]
   accepts a probe defined in the same compilation unit. *)

let f () =
  [%probe "name_is_too_looooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooong" ()];
  [%probe_is_enabled "name_is_too_looooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooong"]
[%%expect.warn {|
File "_", line 1, characters 10-132:
Warning 190 [probe-name-too-long]: This probe name is too long: name_is_too_looooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooong.
  Probe names must be at most 100 characters long.
File "_", line 2, characters 21-143:
Warning 190 [probe-name-too-long]: This probe name is too long: name_is_too_looooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooooong.
  Probe names must be at most 100 characters long.
|}]


let f () = [%probe "a-b" ()]
[%%expect.error {|
File "_", line 1, characters 19-24:
Error: Illegal characters in probe name `a-b'. Probe names may only contain alphanumeric characters or underscores.
|}]


let f () = [%probe_is_enabled "a-b"]
[%%expect.error {|
File "_", line 1, characters 30-35:
Error: Illegal characters in probe name `a-b'. Probe names may only contain alphanumeric characters or underscores.
|}]


(* Malformed payloads. *)

let f () = [%probe 1]
[%%expect.error {|
File "_", line 1, characters 11-21:
Error: Probe points must consist of a name, as a string literal, optionally followed by ~enabled_at_init:true or ~enabled_at_init:false, followed by a single expression of type unit.
|}]


let f () = [%probe_is_enabled 1]
[%%expect.error {|
File "_", line 1, characters 11-32:
Error: %probe_is_enabled points must specify a single probe name as a string literal
|}]


(* [%probe_is_enabled] must name a probe of the same compilation unit. *)

let f () = [%probe_is_enabled "nowhere"]
[%%expect.error {|
File "_", line 1, characters 30-39:
Error: Undefined probe name `nowhere' used in %probe_is_enabled. Not found [%probe "nowhere" ...] in the same compilation unit.
|}]

