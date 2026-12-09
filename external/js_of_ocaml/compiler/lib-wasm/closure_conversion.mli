(* Wasm_of_ocaml compiler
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

type closure =
  { functions : (Code.Var.t * int) list
  ; free_variables : Code.Var.t list
  ; mutable id : int option
  }

type result =
  { program : Code.program
        (** The program with consecutive [Closure] bindings put in dependency
            order. *)
  ; closures : closure Code.Var.Map.t
        (** For each variable bound by a [Closure], its group of mutually
            recursive functions (with their arities) and the variables that
            the group captures. The functions of a group share one [closure]
            value. *)
  ; code_free_variables : Code.Var.Set.t
        (** The toplevel variables referenced by [Code] bodies (which must be
            made globally accessible). *)
  }

val f : Code.program -> result

val code_variables : Code.program -> Code.Var.Set.t
(** Variables bound by [Code] or [External_code] in the program. *)
