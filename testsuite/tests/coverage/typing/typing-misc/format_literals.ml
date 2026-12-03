(* TEST *)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/format_literals.ml. *)

(* A string literal used as a format is elaborated by the type checker into
   the [CamlinternalFormatBasics] value it denotes. Using the formats shows
   that every kind of conversion, flag, padding, precision and formatting
   directive is elaborated as specified in the Printf, Format and Scanf
   documentation. *)

let show label s = Printf.printf "%s: %S\n" label s

(* Integer conversions and their flags. *)
let () =
  show "int flags" (Printf.sprintf "%d|%+d|% d|%i|%+i|% i" 1 2 3 4 5 6)

(* [#] selects the alternate form: a base prefix, or underscores. *)
let () =
  show "int conversions"
    (Printf.sprintf "%x|%#x|%X|%#X|%o|%#o|%u|%#u|%#d|%#i"
       255 255 255 255 8 8 7 1000 1000 1000)

(* Padding and precision, given literally or as arguments. *)
let () =
  show "padding"
    (Printf.sprintf "%*d|%-*d|%.*f|%5s|%-5s|%05d|%.3d"
       4 1 4 2 1 3.14159 "a" "b" 42 7)

let () =
  show "other conversions"
    (Printf.sprintf "%c|%C|%S|%B|%ld|%nd|%Ld" 'a' 'b' "c" true 1l 2n 3L)

let () =
  show "float conversions"
    (Printf.sprintf "%f|%+f|% f|%e|%E|%g|%G|%h|%H|%F|%#F"
       1.5 1.5 1.5 1.5 1.5 1.5 1.5 1.5 1.5 1.5 1.5)

(* [%!] flushes and prints nothing, [%,] is a no-op separator. *)
let () =
  show "user printers"
    (Printf.sprintf "%a|%t|%!|%%|%@|%,." (fun () s -> s) "x" (fun () -> "y"))

(* Boxes, breaks, tags, a magic size, a flush, a forced newline and
   escapes. *)
let () =
  show "formatting"
    (Format.asprintf "@[<hov 2>a@ b@;<1 2>c@,d@]@{<t>e@}@<5>f@?@\ng@@@%%@.")

(* A format argument prints its sub-format, with the canonical
   conversions. *)
let () =
  show "format argument"
    (Printf.sprintf "%{%c%s%d%ld%nd%Ld%f%B%a%t%!%r%_r%{%d%}%(%d%)%}"
       "%c%s%d%ld%nd%Ld%f%B%a%t%!%r%_r%{%d%}%(%d%)")

let () = show "format substitution" (Printf.sprintf "%(%s%)" "<%s>" "x")

(* Scanning: ignored conversions, char sets, counters, and [%0c], which
   peeks at the next character without consuming it. *)
let () =
  Scanf.sscanf "abc 12 xy" "%_c%c%_s %_d %[a-z]%n"
    (fun c s n -> Printf.printf "scan: %C %S %d\n" c s n)

let () =
  Scanf.sscanf "x\ny" "%c\n%l%L%N%_l%0c%_0c"
    (fun a b c d e -> Printf.printf "counters: %C %d %d %d %C\n" a b c d e)

(* [%s@,] reads a string up to the first [,]. *)
let () =
  Scanf.sscanf "ab,c" "%s@,%s" (fun s t -> Printf.printf "scan indication: %S %S\n" s t)

let () =
  Scanf.sscanf "1 2 3 4 5 6 7 8 abc true 1.5"
    "%_i %_x %_X %_o %_u %_ld %_nd %_Ld %_3[a-z] %_B %_f%n"
    (fun n -> Printf.printf "ignored numbers: %d\n" n)

let () =
  Scanf.sscanf "'a' \"b\" 12" "%_C %_S %_5s %n"
    (fun n -> Printf.printf "ignored strings: %d\n" n)

(* Readers, read or ignored. *)
let read_string ib = Scanf.bscanf ib "%s" (fun s -> s)

let () =
  Scanf.sscanf "abc" "%r" read_string (fun s -> show "reader" s)

let () =
  Scanf.sscanf "abc" "%_r%n" read_string
    (fun n -> Printf.printf "ignored reader: %d\n" n)

(* Format arguments and substitutions, read or ignored. *)
let () =
  Scanf.sscanf "\"%d\" 3" "%{%d%} %d"
    (fun f n -> Printf.printf "scanned format argument: %S %d\n"
                  (string_of_format f) n)

let () =
  Scanf.sscanf "\"%d\" 3" "%_{%d%} %d"
    (fun n -> Printf.printf "ignored format argument: %d\n" n)

let () =
  Scanf.sscanf "\"%d\"3" "%(%d%)"
    (fun f n -> Printf.printf "scanned format substitution: %S %d\n"
                  (string_of_format f) n)

let () =
  Scanf.sscanf "\"%d\"3" "%_(%d%)"
    (fun n -> Printf.printf "ignored format substitution: %d\n" n)
