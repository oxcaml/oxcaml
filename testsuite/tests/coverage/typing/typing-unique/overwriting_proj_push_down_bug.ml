(* TEST
   flags += "-extension-universe alpha ";
   flags += "-no-extension mode_polymorphism_alpha";
   oxpect;
*)

(* From testsuite/tests/typing-unique/overwriting_proj_push_down_bug.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type tree =
  | Leaf
  | Node of { l : tree; x : int; r : tree }
[%%expect.type {|
type tree = Leaf | Node of { l : tree; x : int; r : tree; }
|}]

(* This output would be unsound with overwriting:
   If we naively replaced makeblock with reuseblock,
   then we would first overwrite r to have left child lr.
   But then, the overwrite of l still has to read the left child of r
   (as field_imm 0 *match*/329). But this value has been overwritten and so in fact,
   this code drops the rl and sets lr to be the inner child of both l and r.
*)
let swap_inner (t : tree) =
  match t with
  | Node ({ l = Node ({ r = lr } as l); r = Node ({ l = rl } as r) } as t) ->
    Node { t with l = Node { l with r = rl; }; r = Node { r with l = lr; }}
  | _ -> t
[%%expect.type {|
val swap_inner : tree -> tree
|}]
[%%expect.lambda {|
swap_inner =
  (function {nlocal = 0}
    t[value<
       (consts (0))
        (non_consts ([0:
                      value<
                       (consts (0)) (non_consts ([0: *, value<int>, *]))>,
                      value<int>,
                      value<
                       (consts (0)) (non_consts ([0: *, value<int>, *]))>]))>]
    : (consts (0))
       (non_consts ([0:
                     value<(consts (0)) (non_consts ([0: *, value<int>, *]))>,
                     value<int>,
                     value<(consts (0)) (non_consts ([0: *, value<int>, *]))>]))
    (catch
      (if (isint t) (exit 2)
        (let (*match* =a? (field_imm 0 t))
          (if (isint *match*) (exit 2)
            (let (*match* =a? (field_imm 2 t))
              (if (isint *match*) (exit 2)
                (makeblock 0 (value<
                               (consts (0))
                                (non_consts ([0:
                                              value<
                                               (consts (0))
                                                (non_consts ([0: *,
                                                              value<int>, *]))>,
                                              value<int>,
                                              value<
                                               (consts (0))
                                                (non_consts ([0: *,
                                                              value<int>, *]))>]))>,
                  value<int>,value<
                              (consts (0))
                               (non_consts ([0:
                                             value<
                                              (consts (0))
                                               (non_consts ([0: *,
                                                             value<int>, *]))>,
                                             value<int>,
                                             value<
                                              (consts (0))
                                               (non_consts ([0: *,
                                                             value<int>, *]))>]))>)
                  (makeblock 0 (value<
                                 (consts (0))
                                  (non_consts ([0:
                                                value<
                                                 (consts (0))
                                                  (non_consts ([0: *,
                                                                value<int>,
                                                                *]))>,
                                                value<int>,
                                                value<
                                                 (consts (0))
                                                  (non_consts ([0: *,
                                                                value<int>,
                                                                *]))>]))>,
                    value<int>,value<
                                (consts (0))
                                 (non_consts ([0:
                                               value<
                                                (consts (0))
                                                 (non_consts ([0: *,
                                                               value<int>, *]))>,
                                               value<int>,
                                               value<
                                                (consts (0))
                                                 (non_consts ([0: *,
                                                               value<int>, *]))>]))>)
                    (field_imm 0 *match*) (field_int 1 *match*)
                    (field_imm 0 *match*))
                  (field_int 1 t)
                  (makeblock 0 (value<
                                 (consts (0))
                                  (non_consts ([0:
                                                value<
                                                 (consts (0))
                                                  (non_consts ([0: *,
                                                                value<int>,
                                                                *]))>,
                                                value<int>,
                                                value<
                                                 (consts (0))
                                                  (non_consts ([0: *,
                                                                value<int>,
                                                                *]))>]))>,
                    value<int>,value<
                                (consts (0))
                                 (non_consts ([0:
                                               value<
                                                (consts (0))
                                                 (non_consts ([0: *,
                                                               value<int>, *]))>,
                                               value<int>,
                                               value<
                                                (consts (0))
                                                 (non_consts ([0: *,
                                                               value<int>, *]))>]))>)
                    (field_imm 2 *match*) (field_int 1 *match*)
                    (field_imm 2 *match*))))))))
     with (2) t))
|}]
