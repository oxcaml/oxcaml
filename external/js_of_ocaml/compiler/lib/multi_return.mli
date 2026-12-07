(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(** Functions that return several values ([Code.Return_multi], called with
    [Code.Let_multi]), which the OxCaml JSIR backend produces for functions
    returning unboxed products. *)

val supported : target:Code.jsir_target -> bool
(** Whether the code generator compiles functions that return several values
    as such: only for WebAssembly, when the code is not CPS-transformed, and
    unless disabled with [--disable multi-return]. Otherwise, the program is
    [lower]ed when it is read, and the rest of the compiler never sees
    [Code.Let_multi] or [Code.Return_multi]. The choice only depends on the
    target and the effects backend, which are the same for all the compilation
    units of a program. The effects backend is only consulted for WebAssembly,
    so it does not have to be set to read JavaScript units. *)

val lower : Code.program -> Code.program
(** Make each function that returns several values return them in an
    immutable block of tag 0 instead, which the callers read the fields of.
    Afterwards, the program has no [Code.Let_multi] or [Code.Return_multi],
    and every closure, code and function slot returns one value. *)
