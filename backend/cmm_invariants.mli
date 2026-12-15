(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Vincent Laviron, OCamlPro                        *)
(*                                                                        *)
(*   Copyright 2017 OCamlPro SAS                                          *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

(** Check a number of continuation-related invariants *)

(* Currently, this checks that :
   - Every use of a continuation occurs within the scope of its handler
   - Exit instructions take the same number of arguments as their handler.
   - In every function declaration, a given continuation can only be
   declared in a single handler.

   This is intended to document what invariants the backend can rely upon.
   The first two would trigger errors later, and the last one, while
   harmless for now, is not that hard to ensure, could be useful for
   future work on the backend, and helped detect a code duplication bug.

   These invariants are not checked by default, but the check can be turned
   on with the -dcmm-invariants compilation flag.
*)

(** [run ppf fundecl] analyses the given function, and returns whether
    any errors were encountered (with corresponding error messages printed
    on the given formatter). *)
val run : Format.formatter -> Cmm.fundecl -> bool

(** Checks that the types of words ([Cmm.machtype_component]) are used
    consistently in the body of a function:

    - A [Naked_int], a [Code_pointer], a float and a vector are never used at
      another type, and no other type at theirs. In particular a [Val] is
      never used as a [Naked_int], or the converse, without a [Cword_cast].
    - Only two operations take a [Naked_int] narrower than a word as an
      argument whose bits they read: [Cextend_int], and a store of its width
      or of a narrower one, which writes it. Every other operation reads whole
      words, including the arguments whose type no signature gives (see
      below). A narrow [Naked_int] can still be carried: bound by a let,
      joined, passed to a handler whose parameter has a narrow type, and be an
      operand of [Ccsel] or [Copaque] at a narrow type. It cannot cross a call:
      the parameters and the result of a function, and the declared result of
      a call, are whole words. A [Naked_int] can be used at a narrower width,
      which ignores its high bits.
    - An [Out_of_heap_data_pointer] or [Addr] is never used as a [Val]. The
      sound uses in the other direction are allowed: a [Val] that the GC can
      ignore as an [Out_of_heap_data_pointer], and a [Val] or
      [Out_of_heap_data_pointer] as an [Addr].
    - No [Cword_cast] gives a word a type that may point into the heap: a
      [Val] that may be a heap block, or an [Addr] (see [Cmm.is_cast_target]).
      This holds also for a cast whose argument does not return.
    - Where the branches of an if-then-else, switch or catch join, the type is
      the least upper bound of their types ([Cmm.lub_component_opt]), which
      must exist.

    - The fields of a new block whose header is a constant fill the block
      that the header describes. The words that the GC scans are values. The
      others are not words that the GC has to update: a [Val] that may be a
      heap block, or an [Addr]. A field that occupies several words is
      checked word by word. The fields of a block whose header is that of a
      closure are not checked: the header does not say which of them the GC
      scans. No new block has an infix header. A block with the header of a
      continuation has the kind and the size of one, is in the heap, and has
      no field that the GC has to update. A block with the header of a lazy or
      forwarding block has one field, which the GC scans.
    - An operation has as many arguments as it expects.

    Any [Val] can be used at any other class of [Val]: the checker does not
    verify that a value is of the class its type claims.

    An expression has the type of the registers that instruction selection
    gives it. In particular a [Ctuple_field] has the type of the component that
    it projects, and a [Cadda] the type that follows from that of its base.

    Types that occupy several words are checked componentwise. When an
    operation does not determine the type of an argument (e.g. an application
    whose signature is unavailable), the argument is checked on its own, and
    its type is only checked to be whole words.

    @raise Error on the first violation. The error is reported at the source
    location of the offending operation, or at that of the function if the
    operation has none, like a type error in the source: code that uses an
    unsafe primitive at types whose layouts differ could provoke it. *)
val check_machtypes : Cmm.fundecl -> unit

type error

exception Error of error * Debuginfo.t
