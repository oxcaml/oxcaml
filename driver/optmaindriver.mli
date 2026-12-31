(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*           Damien Doligez, projet Moscova, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2000 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* [main argv ppf] runs the compiler with arguments [argv], printing any
   errors encountered to [ppf], and returns the exit code.
   [realpath] and [readlink] are [Unix.realpath] and [Unix.readlink], which
   return [None] if the call fails. [symlink] is [Unix.symlink], which returns
   the system's description of the error if the call fails. The Lean driver
   uses them.

   NB: Due to internal state in the compiler, calling [main] twice during
   the same process is unsupported. *)
val main
   : (module Compiler_owee.Unix_intf.S)
  -> realpath:(string -> string option)
  -> readlink:(string -> string option)
  -> symlink:(target:string -> link:string -> (unit, string) result)
  -> string array
  -> Format.formatter
  -> flambda2:(module Optcomp_intf.Flambda2)
  -> int
