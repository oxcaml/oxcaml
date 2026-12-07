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

(** Optimizations for the explicit Flambda closure representation
    ([Code.Code], [Code.Set_of_closures], ...), which other optimization
    passes treat as opaque. *)

val f : profile:Profile.t -> inline:bool -> Code.program -> Code.program
(** Optimize Flambda closure constructs in a program:
    - Resolve projections from the closures of a known [Set_of_closures],
      and turn their full applications into [Apply_code] (or into the
      [Multi_apply_code] of a [Let_multi]).
    - Omit the closure argument in [Apply_code] when the target [Code] does
      not use its closure parameter.
    - When [inline] is [true], inline selected direct calls using the same
      criteria as {!Inline.f}, then re-run projection and call resolution.

    Returns the program unchanged if it contains no Flambda closures. *)
