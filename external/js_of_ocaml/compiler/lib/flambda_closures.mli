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

val f : Code.program -> Code.program
(** Replace each [Project_value_slot] from a closure whose [Set_of_closures]
    is known with the variable that the set stores in that slot.

    Returns the program unchanged if it contains no Flambda closures. *)
