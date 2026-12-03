(* [Oprint]'s printers of values and of the exceptions of toplevel phrases,
   which the toplevel uses for the values it computes (expect tests that are
   type-checked but not run never print one): each line shows a value and how it
   is printed, in OCaml syntax. *)

open Outcometree

let id s = Oide_ident { printed_name = s }

let show name v = Format.printf "%s: %a@." name !Oprint.out_value v

(* We cannot use the [float32] type in the compiler. *)
external float32_of_string : string -> Obj.t = "caml_float32_of_string"

let () =
  match Sys.argv with
  | [| _; "utf8" |] ->
    show
      ("OCAMLTOP_UTF_8=" ^ Sys.getenv "OCAMLTOP_UTF_8")
      (Oval_string ("\xc3\xa9\n", 100, Ostr_string));
    exit 0
  | _ -> ()

let () =
  show "int" (Oval_int 42);
  show "int8, int16" (Oval_list [Oval_int8 1; Oval_int16 2]);
  show "int32, int64, nativeint"
    (Oval_tuple
       [None, Oval_int32 1l; None, Oval_int64 2L; None, Oval_nativeint 3n]);
  show "char" (Oval_char 'c');
  show "stuff" (Oval_stuff "<abstr>");
  (* Floats always have a dot or an exponent, and use the shortest of 12, 15 or
     18 significant digits that reads back as the same float. *)
  show "floats"
    (Oval_list
       (List.map
          (fun f -> Oval_float f)
          [ 1.;
            0.1;
            123456789012345.;
            1. /. 3.;
            1e100;
            2.5e-10;
            Float.nan;
            Float.infinity;
            Float.neg_infinity ]));
  show "float32" (Oval_float32 (float32_of_string "1.5"));
  show "floatarray" (Oval_floatarray (Float.Array.of_list [1.; 2.5]));
  show "arrays"
    (Oval_list
       [ Oval_array ([Oval_int 1; Oval_int 2], Mutable);
         Oval_array ([Oval_int 3], Immutable) ]);
  show "records"
    (Oval_list
       [ Oval_record [id "a", Oval_int 1; id "b", Oval_char 'x'];
         Oval_record_unboxed_product [id "c", Oval_int 2] ]);
  show "labelled tuple" (Oval_tuple [Some "x", Oval_int 1; None, Oval_int 2])

(* Strings: control characters, quotes and backslashes are escaped; long ones
   are truncated (but at least 8 characters are shown); bytes print as a call to
   [Bytes.of_string]. *)
let () =
  show "string" (Oval_string ("a\"b\\c\n\t\r\b\x01\x7f", 100, Ostr_string));
  show "plain string" (Oval_string ("abc", 100, Ostr_string));
  show "truncated string" (Oval_string ("abcdefghijkl", 2, Ostr_string));
  show "bytes" (Oval_string ("ab\n", 100, Ostr_bytes));
  (* [OCAMLTOP_UTF_8=false] escapes strings as [%S] does; other values of the
     variable (or none) as above. The cases run in a copy of this test with the
     variable set. *)
  List.iter
    (fun v ->
      Format.printf "@?";
      ignore
        (Sys.command
           (Printf.sprintf "OCAMLTOP_UTF_8=%s %s utf8" v
              (Filename.quote Sys.executable_name))))
    ["false"; "true"; "maybe"]

(* Constructors and variants: arguments that are negative numbers, or bytes, are
   parenthesized, as are constructors with arguments inside another
   constructor's argument. *)
let () =
  show "constant constructor" (Oval_constr (id "None", []));
  show "true, false and M.true"
    (Oval_list
       [ Oval_constr (Oide_ident { printed_name = "true" }, []);
         Oval_constr (Oide_ident { printed_name = "false" }, []);
         Oval_constr (Oide_dot (id "M", "true"), []) ]);
  show "(::) and a qualified constructor"
    (Oval_list
       [ Oval_constr (id "::", [Oval_int 1; Oval_int 2]);
         Oval_constr (Oide_dot (id "M", "C"), [Oval_int 1]) ]);
  show "nested constructor"
    (Oval_constr (id "Some", [Oval_constr (id "Some", [Oval_int 1])]));
  show "negative arguments"
    (Oval_list
       (List.map
          (fun v -> Oval_constr (id "C", [v]))
          [ Oval_int (-1);
            Oval_int8 (-1);
            Oval_int16 (-1);
            Oval_int32 (-1l);
            Oval_int64 (-1L);
            Oval_nativeint (-1n);
            Oval_float (-1.);
            Oval_float (-0.);
            Oval_float32 (float32_of_string "-1.") ]));
  show "positive arguments"
    (Oval_list
       (List.map
          (fun v -> Oval_constr (id "C", [v]))
          [ Oval_int 1;
            Oval_int8 1;
            Oval_int16 1;
            Oval_int32 1l;
            Oval_int64 1L;
            Oval_nativeint 1n;
            Oval_float 1.;
            Oval_float32 (float32_of_string "1.") ]));
  show "bytes argument"
    (Oval_constr (id "C", [Oval_string ("ab", 100, Ostr_bytes)]));
  show "variants"
    (Oval_list
       [ Oval_variant ("A", None);
         Oval_variant ("B", Some (Oval_int 1));
         Oval_variant ("C", Some (Oval_variant ("D", Some (Oval_int 2)))) ]);
  show "lazy" (Oval_lazy (Oval_lazy (Oval_int 1)));
  show "constructors in a tuple"
    (Oval_tuple [None, Oval_constr (id "Some", [Oval_int 1]); None, Oval_int 2])

(* The toplevel's message for an exception raised by a phrase. *)
let show_exn name exn =
  Format.printf "%s:@.%a" name !Oprint.out_phrase
    (Ophr_exception (exn, Oval_constr (id "Exit", [])))

exception With_printer

let () =
  show_exn "out of memory" Out_of_memory;
  show_exn "stack overflow" Stack_overflow;
  show_exn "an exception" Exit;
  Printexc.register_printer (function
    | With_printer -> Some "printed by its printer"
    | _ -> None);
  show_exn "an exception with a printer" With_printer
