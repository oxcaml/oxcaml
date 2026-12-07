(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2016 OCamlPro SAS                                    *)
(*   Copyright 2014--2016 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type payload =
  { size : int;
    arity : [`Unarized] Flambda_arity.t;
    result_arity : [`Unarized] Flambda_arity.t
  }

include Slot.Make (struct
  let colour = Flambda_colours.function_slot

  type nonrec payload = payload

  let print_payload ppf { size; arity = _; result_arity = _ } =
    Format.fprintf ppf " [size %d]" size
end)

let create compilation_unit ~name ~size ~arity ~result_arity =
  let erase_subkinds arity =
    Flambda_arity.unarized_components arity
    |> List.map Flambda_kind.With_subkind.erase_subkind
    |> Flambda_arity.create_singletons
  in
  create compilation_unit ~name
    { size;
      arity = erase_subkinds arity;
      result_arity = erase_subkinds result_arity
    }

let size t = (payload t).size

let arity t = (payload t).arity

let result_arity t = (payload t).result_arity

let size_from_arity ~num_complex_params ~is_tupled =
  match Clflags.jsir_target () with
  | Some Wasm ->
    (* Each function slot occupies one entry in the environment array of its set
       of closures (see [Jsir.Set_of_closures]). *)
    1
  | Some Js | None -> if is_tupled || num_complex_params > 1 then 3 else 2

let header_size () =
  match Clflags.jsir_target () with Some Wasm -> 0 | Some Js | None -> 1
