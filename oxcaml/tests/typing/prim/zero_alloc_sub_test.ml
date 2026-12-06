(* [Zero_alloc.sub] on arguments the compiler never passes: value descriptions
   never contain [Assume] (it is rejected in signatures and turned into [Check]
   in inferred ones), and the compiler only constrains a variable by itself. *)

let loc = Location.none

let check ~strict ~arity : Zero_alloc.const =
  Check
    { strict;
      opt = false;
      arity;
      partial = false;
      loc;
      custom_error_msg = None
    }

let assume ~strict ~arity : Zero_alloc.const =
  Assume
    { strict;
      never_returns_normally = false;
      never_raises = false;
      arity;
      partial = false;
      loc
    }

let sub name za1 za2 =
  match Zero_alloc.sub za1 za2 with
  | Ok () -> Format.printf "%s: ok@." name
  | Error e ->
    Format.printf "%s: @[%a@]@." name
      (Format_doc.compat Zero_alloc.print_error)
      e
  | exception Misc.Fatal_error -> Format.printf "%s: fatal error@." name

let const = Zero_alloc.create_const

let () =
  sub "assume <= check"
    (const (assume ~strict:false ~arity:1))
    (const (check ~strict:false ~arity:1));
  sub "assume <= strict check"
    (const (assume ~strict:false ~arity:1))
    (const (check ~strict:true ~arity:1));
  sub "strict assume <= check of other arity"
    (const (assume ~strict:true ~arity:1))
    (const (check ~strict:false ~arity:2));
  sub "check <= assume"
    (const (check ~strict:false ~arity:1))
    (const (assume ~strict:false ~arity:1));
  sub "var <= other var"
    (Zero_alloc.create_var loc 1)
    (Zero_alloc.create_var loc 1)
