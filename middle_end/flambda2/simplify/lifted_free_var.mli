(******************************************************************************
 *                                   OxCaml                                   *
 *                          Basile Clément, OCamlPro                          *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 OCamlPro                                                *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(** A lifted free var represents a variable that was in the original
    (pre-lifting) scope of a lifted continuation, but is no longer in its lifted
    scope. This includes the parameters of the continuation we are lifting out
    of, as well as any variable defined before the lifted continuation.

    It is used to uniquely identify the extra ("lifted") parameters added to
    lifted continuations.

    {b Example}

    Consider the following continuation:

    {[
    let[@local] k x y =
      let[@local] k0 () = x in
      let z = not y in
      let[@local] k1 () = z in
      match x with false -> k0 () | true -> k1 ()
    ]}

    and assume we are lifting [k0] and [k1] out of [k]. We will create lifted
    free vars for [x], [y] and [z], and each lifted continuation will have extra
    parameters for each of the lifted free vars in scope at its original
    definition point: [x] and [y] for [k0]; [x], [y] and [z] for [k1].

    The code after lifting is equivalent to:

    {[
            let[@local] k0 x y = x in
            let[@local] k1 x y z = z in
            let[@local] k x y =
                    let z = not y in
     match x with
     | false -> k0 x y
     | true -> k1 x y z
    ]} *)

type t

include Container_types.S with type t := t

val create : Bound_parameter.t -> t

val var : t -> Variable.t

val simple : t -> Simple.t

val kind : t -> Flambda_kind.With_subkind.t

val rename_list_as_bound_parameters : t list -> Renaming.t * Bound_parameters.t

(** [place_lifted ~is_exn_handler ~lifted l] adds lifted variables (parameters
    or arguments) from [lifted] to the list [l].

    Lifted variables come first, except in exception handlers, where they come
    last, because the first param must remain the exception bucket. *)
val place_lifted : is_exn_handler:bool -> lifted:'a list -> 'a list -> 'a list
