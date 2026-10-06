(* TEST
   compile_only = "true";
   flambda2;
   expect.opt with dump-simplify;
 *)

[@@@ocaml.flambda_o3]


type t = A of (int -> int) | B of (int -> int)

(* It used to be that we were only able to record a single relation between a
   naked immediate value and a variant. This test shows a situation where it is
   useful to be able to have multiple such relations.

   When tracking a single relation, in the re-simplification of [k] when it is
   called as the result of [r], we forget its relation with either [x] or [y],
   and can only inline one of the two calls in each branch -- the other remain
   as an indirect call.
 *)

let r =
  let f x = x in
  let g x = x in
  let k x y =
    match x, y with
    | A _, A _ | B _, B _ ->
      begin match x, y with
      | A ax, A ay -> ax (ay 0)
      | B bx, B by -> by (bx 0)
      | _ -> assert false
      end
    | _ -> assert false
  in
  let x = if Sys.opaque_identity true then A f else B g in
  let y = if Sys.opaque_identity true then A g else B f in
  (k[@inlined]) x y
[%%expect_fexpr Simplify{|
let $immstring_2 = "" in
let $const_block_3 = Block 0 ($immstring_2, 27, 11) in
let $Pmakeblock_4 =
  Block 0 ($`*predef*`.caml_exn_Assert_failure, $const_block_3)
in
let $camlTOP3 = Block 0 (0) in
(let Popaque = %opaque (1) in
 let untagged = %untag_imm (Popaque) in
 switch untagged
   | 0 -> k (1i)
   | 1 -> k (0i))
  where k (tag : imm) =
    ((let Popaque = %opaque (1) in
      let untagged = %untag_imm (Popaque) in
      switch untagged
        | 0 -> k (1i)
        | 1 -> k (0i))
       where k (tag_1 : imm) =
         (switch tag
<<<<<<< HEAD
            | 0 -> k1
            | 1 -> k2
            where k2 =
              switch tag_1
                | 0 -> exn pop(regular exn) ($Pmakeblock_4)
                | 1 -> k
||||||| parent of e9ea169fd4 (rework lifted constants)
            | 0 -> k1
            | 1 -> k2
            where k2 =
              switch tag_1
                | 0 -> error pop(regular error) ($camlTOP3__Pmakeblock_4)
                | 1 -> k
=======
            | 0 -> k
            | 1 -> k1
>>>>>>> e9ea169fd4 (rework lifted constants)
            where k1 =
              switch tag_1
<<<<<<< HEAD
                | 0 -> k
                | 1 -> exn pop(regular exn) ($Pmakeblock_4)))
  where k =
    let $. = Block 0 (0) in
    goto ret ($.)
||||||| parent of e9ea169fd4 (rework lifted constants)
                | 0 -> k
                | 1 -> error pop(regular error) ($camlTOP3__Pmakeblock_4)))
  where k =
    let $camlTOP3 = Block 0 (0) in
    cont done ($camlTOP3)
=======
                | 0 -> error pop(regular error) ($camlTOP3__Pmakeblock_4)
                | 1 -> done ($camlTOP3)
            where k =
              switch tag_1
                | 0 -> done ($camlTOP3)
                | 1 -> error pop(regular error) ($camlTOP3__Pmakeblock_4)))
>>>>>>> e9ea169fd4 (rework lifted constants)
|}]
