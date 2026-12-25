(* TEST
 flags = "-djsir -nopervasives";
 jsir;
*)

(* Checks the compile-time constants ([Sys.word_size], [Sys.backend_type],
   ...) in the JSIR produced by Flambda 2. The ones that are the same wherever
   the program is run are constants, which Flambda 2 simplifies with; the
   program checks that they are equal to what the runtime primitives they
   replace return. The others ([Sys.unix], ...) are still calls to the
   runtime. *)

external ( = ) : 'a -> 'a -> bool = "%equal"
external ( + ) : int -> int -> int = "%addint"
external raise : exn -> 'a = "%raise"

type backend_type =
  | Native
  | Bytecode
  | Other of string

type counter = { mutable count : int }

external big_endian : unit -> bool = "%big_endian"
external word_size : unit -> int = "%word_size"
external int_size : unit -> int = "%int_size"
external max_wosize : unit -> int = "%max_wosize"
external ostype_unix : unit -> bool = "%ostype_unix"
external ostype_win32 : unit -> bool = "%ostype_win32"
external ostype_cygwin : unit -> bool = "%ostype_cygwin"
external backend_type : unit -> backend_type = "%backend_type"
external standard_library_default : unit -> string
  = "%standard_library_default"
external arch_amd64 : unit -> bool = "%arch_amd64"
external arch_arm64 : unit -> bool = "%arch_arm64"

external runtime_big_endian : unit -> bool = "caml_sys_const_big_endian"
external runtime_word_size : unit -> int = "caml_sys_const_word_size"
external runtime_int_size : unit -> int = "caml_sys_const_int_size"
external runtime_max_wosize : unit -> int = "caml_sys_const_max_wosize"
external runtime_ostype_cygwin : unit -> bool = "caml_sys_const_ostype_cygwin"
external runtime_backend_type : unit -> backend_type
  = "caml_sys_const_backend_type"

exception Unexpected of string

let[@inline never] check name x ~expected =
  if x = expected then () else raise (Unexpected name)

let () =
  check "big_endian" (big_endian ()) ~expected:(runtime_big_endian ());
  check "word_size" (word_size ()) ~expected:(runtime_word_size ());
  check "int_size" (int_size ()) ~expected:(runtime_int_size ());
  check "max_wosize" (max_wosize ()) ~expected:(runtime_max_wosize ());
  check "ostype_cygwin" (ostype_cygwin ()) ~expected:(runtime_ostype_cygwin ());
  check "backend_type" (backend_type ()) ~expected:(runtime_backend_type ())

(* Flambda 2 simplifies these to constants. *)
let[@inline never] bytes_per_word () = if word_size () = 64 then 8 else 4

let[@inline never] is_native () =
  match backend_type () with Native -> true | Bytecode | Other _ -> false

(* These are computed by the runtime. *)
let[@inline never] runtime_dependent () =
  ( ostype_unix (),
    ostype_win32 (),
    standard_library_default (),
    arch_amd64 (),
    arch_arm64 () )

(* The argument of the primitive is evaluated in both cases. *)
let counter = { count = 0 }

let[@inline never] incr () = counter.count <- counter.count + 1

let () =
  let (_ : int) = word_size (incr ()) in
  let (_ : bool) = ostype_unix (incr ()) in
  check "arguments evaluated" counter.count ~expected:2
