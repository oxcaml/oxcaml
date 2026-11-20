(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Values as patterns pretty printer *)

open Asttypes
open Typedtree
open Data_types
open Format_doc

let is_cons = function
| {cstr_name = "::"} -> true
| _ -> false

let pretty_const c = match c with
| Const_int i -> Printf.sprintf "%d" i
| Const_char c -> Printf.sprintf "%C" c
| Const_untagged_char c ->
  Printf.sprintf "#%C" (Char.chr (Numbers.Int8.to_int c land 0xff))
| Const_string (s, _, _) -> Printf.sprintf "%S" s
| Const_float f -> Printf.sprintf "%s" f
| Const_float32 f -> Printf.sprintf "%s" f
| Const_unboxed_float f -> Printf.sprintf "%s" (Misc.format_as_unboxed_literal f)
| Const_unboxed_float32 f -> Printf.sprintf "%ss" (Misc.format_as_unboxed_literal f)
| Const_int8 i -> Printf.sprintf "%ds" (Numbers.Int8.to_int i)
| Const_int16 i -> Printf.sprintf "%dS" (Numbers.Int16.to_int i)
| Const_int32 i -> Printf.sprintf "%ldl" i
| Const_int64 i -> Printf.sprintf "%LdL" i
| Const_nativeint i -> Printf.sprintf "%sn" (Targetint.to_string i)
| Const_untagged_int i ->
  Printf.sprintf "%sm" (Misc.format_as_unboxed_literal (Int.to_string i))
| Const_untagged_int8 i ->
  Printf.sprintf "%ss"
    (Misc.format_as_unboxed_literal (Int.to_string (Numbers.Int8.to_int i)))
| Const_untagged_int16 i ->
  Printf.sprintf "%sS"
    (Misc.format_as_unboxed_literal (Int.to_string (Numbers.Int16.to_int i)))
| Const_unboxed_int32 i ->
  Printf.sprintf "%sl" (Misc.format_as_unboxed_literal (Int32.to_string i))
| Const_unboxed_int64 i ->
  Printf.sprintf "%sL" (Misc.format_as_unboxed_literal (Int64.to_string i))
| Const_unboxed_nativeint i ->
  Printf.sprintf "%sn" (Misc.format_as_unboxed_literal (Targetint.to_string i))

let bool ppf = function
  | false -> fprintf ppf "false"
  | true -> fprintf ppf "true"

let pretty_extra ppf (cstr, _loc, _attrs) pretty_rest rest =
  match cstr with
  | Tpat_unpack ->
     fprintf ppf "@[(module %a)@]" pretty_rest rest
  | Tpat_constraint _ ->
     fprintf ppf "@[(%a : _)@]" pretty_rest rest
  | Tpat_type _ ->
     fprintf ppf "@[(# %a)@]" pretty_rest rest
  | Tpat_open _ ->
     fprintf ppf "@[(# %a)@]" pretty_rest rest
  | Tpat_inspected_type _ ->
     fprintf ppf "%a" pretty_rest rest

let rec pretty_val : type k . _ -> k general_pattern -> _ = fun ppf v ->
  match v.pat_extra with
    | extra :: rem ->
       pretty_extra ppf extra
         pretty_val { v with pat_extra = rem }
    | [] ->
  let pretty_record ~unboxed lvs =
    let filtered_lvs = List.filter
        (function
          | (_,_,{pat_desc=Tpat_any}) -> false (* do not show lbl=_ *)
          | _ -> true) lvs in
    let hash = if unboxed then "#" else "" in
    begin match filtered_lvs with
    | [] -> fprintf ppf "%s{ _ }" hash
    | (_, lbl, _) :: q ->
        let elision_mark ppf =
          (* we assume that there is no label repetitions here *)
            if Array.length lbl.lbl_all > 1 + List.length q then
              fprintf ppf ";@ _@ "
            else () in
        fprintf ppf "@[%s{%a%t}@]"
          hash pretty_lvals filtered_lvs elision_mark
    end
  in
  match v.pat_desc with
  | Tpat_any -> fprintf ppf "_"
  | Tpat_var { id = x; _ } -> fprintf ppf "%s" (Ident.name x)
  | Tpat_constant c -> fprintf ppf "%s" (pretty_const c)
  | Tpat_unboxed_unit -> fprintf ppf "#()"
  | Tpat_unboxed_bool b -> fprintf ppf "#%a" bool b
  | Tpat_tuple vs ->
      fprintf ppf "@[(%a)@]" (pretty_list  pretty_labeled_val_sort ",") vs
  | Tpat_unboxed_tuple vs ->
      fprintf ppf "@[#(%a)@]" (pretty_list pretty_labeled_val_sort ",") vs
  | Tpat_construct (_, cstr, _, [], _) ->
      fprintf ppf "%s" cstr.cstr_name
  | Tpat_construct (_, cstr, _, [(_, w)], None) ->
      fprintf ppf "@[<2>%s@ %a@]" cstr.cstr_name pretty_arg w
  | Tpat_construct (_, cstr, _, vs, vto) ->
      let name = cstr.cstr_name in
      let vs = List.map snd vs in
      begin match (name, vs, vto) with
        ("::", [v1;v2], None) ->
          fprintf ppf "@[%a::@,%a@]" pretty_car v1 pretty_cdr v2
      | (_, _, None) ->
          fprintf ppf "@[<2>%s@ @[(%a)@]@]" name (pretty_vals ",") vs
      | (_, _, Some ([], _t)) ->
          fprintf ppf "@[<2>%s@ @[(%a : _)@]@]" name (pretty_vals ",") vs
      | (_, _, Some (vl, _t)) ->
          let vars = List.map (fun (x, _) -> Ident.name x.txt) vl in
          fprintf ppf "@[<2>%s@ (type %s)@ @[(%a : _)@]@]"
            name (String.concat " " vars) (pretty_vals ",") vs
      end
  | Tpat_variant (l, None, _) ->
      fprintf ppf "`%s" l
  | Tpat_variant (l, Some w, _) ->
      fprintf ppf "@[<2>`%s@ %a@]" l pretty_arg w
  | Tpat_record (lvs,_,_) -> pretty_record ~unboxed:false lvs
  | Tpat_record_unboxed_product (lvs,_,_) -> pretty_record ~unboxed:true lvs
  | Tpat_array (am, _arg_sort, vs) ->
      let punct = if Types.is_mutable am then '|' else ':' in
      fprintf ppf "@[[%c %a %c]@]" punct (pretty_vals " ;") vs punct
  | Tpat_slice { mutability; elements; _ } ->
      let punct = if Types.is_mutable mutability then '|' else ':' in
      let is_any p = match p.pat_desc with Tpat_any -> true | _ -> false in
      let patterns = List.map (fun v -> `Pattern v) in
      let items =
        match elements with
        | Tslice_closed vs -> patterns vs
        | Tslice_open { prefix; rest_var = None; suffix }
          when List.for_all is_any suffix ->
            (* A suffix of wildcards can be printed as part of the prefix *)
            patterns (prefix @ suffix) @ [`Rest None]
        | Tslice_open { prefix; rest_var; suffix } ->
            patterns prefix @ [`Rest rest_var] @ patterns suffix
      in
      let pretty_item ppf = function
        | `Pattern v -> pretty_val ppf v
        | `Rest None -> fprintf ppf ".."
        | `Rest (Some (Tslice_rest_var { id; _ })) ->
            fprintf ppf ".. as %s" (Ident.name id)
      in
      begin match items with
      | [] -> fprintf ppf "@[[&%c %c]@]" punct punct
      | _ ->
          fprintf ppf "@[[&%c %a %c]@]" punct
            (pretty_list pretty_item " ;") items punct
      end
  | Tpat_addr (Mutable _, _, v) ->
      fprintf ppf "@[<2>addr_@ %a@]" pretty_arg v
  | Tpat_addr (Immutable, _, v) ->
      fprintf ppf "@[<2>addr_imm_@ %a@]" pretty_arg v
  | Tpat_deref { pattern = None; id = x; _ } ->
      fprintf ppf "@[<2>deref_@ %s@]" (Ident.name x)
  | Tpat_deref { pattern = Some v; id = x; _ } ->
      fprintf ppf "@[(%a@ as deref_ %s)@]" pretty_val v (Ident.name x)
  | Tpat_lazy v ->
      fprintf ppf "@[<2>lazy@ %a@]" pretty_arg v
  | Tpat_alias { pattern = v; id = x; _ } ->
      fprintf ppf "@[(%a@ as %a)@]" pretty_val v Ident.doc_print x
  | Tpat_value v ->
      fprintf ppf "%a" pretty_val (v :> pattern)
  | Tpat_exception v ->
      fprintf ppf "@[<2>exception@ %a@]" pretty_arg v
  | Tpat_or _ ->
      fprintf ppf "@[(%a)@]" pretty_or v
  | Tpat_fun_layout { id; _ } -> fprintf ppf "%s" (Ident.name id)

and pretty_car ppf v = match v.pat_desc with
| Tpat_construct (_,cstr, _,[_ ; _], None)
    when is_cons cstr ->
      fprintf ppf "(%a)" pretty_val v
| _ -> pretty_val ppf v

and pretty_cdr ppf v = match v.pat_desc with
| Tpat_construct (_,cstr, _, [(_, v1) ; (_, v2)], None)
    when is_cons cstr ->
      fprintf ppf "%a::@,%a" pretty_car v1 pretty_cdr v2
| _ -> pretty_val ppf v

and pretty_arg ppf v = match v.pat_desc with
| Tpat_construct (_,_,_,_::_,None)
| Tpat_variant (_, Some _, _)
| Tpat_lazy _
| Tpat_addr _
| Tpat_deref { pattern = None; _ } -> fprintf ppf "(%a)" pretty_val v
|  _ -> pretty_val ppf v

and pretty_or : type k . _ -> k general_pattern -> _ = fun ppf v ->
  match v.pat_desc with
  | Tpat_or (v,w,_) ->
      fprintf ppf "%a|@,%a" pretty_or v pretty_or w
  | _ -> pretty_val ppf v

and pretty_list : type k . (_ -> k -> _) -> _ -> _ -> k list -> _ =
  fun print_val sep ppf ->
    function
    | [] -> ()
    | [v] -> print_val ppf v
    | v::vs ->
        fprintf ppf "%a%s@ %a" print_val v sep (pretty_list print_val sep) vs

and pretty_vals sep = pretty_list pretty_val sep

and pretty_labeled_val_sort ppf (l, p, _) =
  begin match l with
  | Some s -> fprintf ppf "~%s:" s
  | None -> ()
  end;
  pretty_val ppf p

and pretty_lvals : 'a. _ -> (_ * 'a gen_label_description * _) list -> _ =
  fun ppf -> function
  | [] -> ()
  | [_,lbl,v] ->
      fprintf ppf "%s=%a" lbl.lbl_name pretty_val v
  | (_, lbl,v)::rest ->
      fprintf ppf "%s=%a;@ %a"
        lbl.lbl_name pretty_val v pretty_lvals rest

let top_pretty ppf v =
  fprintf ppf "@[%a@]" pretty_val v

let pretty_pat ppf p =
  top_pretty ppf p ;
  pp_print_flush ppf ()

type 'k matrix = 'k general_pattern list list

let pretty_line ppf line =
  fprintf ppf "@[";
  List.iter (fun p ->
      fprintf ppf "<%a>@ "
        pretty_val p
    ) line;
  fprintf ppf "@]"

let pretty_matrix ppf (pss : 'k matrix) =
  fprintf ppf "@[<v 2>  %a@]"
    (pp_print_list ~pp_sep:pp_print_cut pretty_line)
    pss

module Compat = struct
  let pretty_pat ppf x = compat pretty_pat ppf x
  let pretty_line ppf x = compat pretty_line ppf x
  let pretty_matrix ppf x = compat pretty_matrix ppf x
end
