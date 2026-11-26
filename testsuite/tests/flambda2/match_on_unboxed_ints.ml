(* TEST
 flambda2;
 flags += " -O3";
 expect.opt with dump-simplify;
*)

(* CR lambda/flambda: Improve match compilation when matching unboxed ints. *)

let map_ints_to_float_constants = function
  | #0n -> #0.
  | #1n -> #1.
  | #2n -> #2.
  | #3n -> #3.
  | _ -> #4.
;;
[%%expect_fexpr Simplify{|
let code map_ints_to_float_constants_0 deleted in
let code loopify(never) size(60) newer_version_of(map_ints_to_float_constants_0)
      map_ints_to_float_constants_0_1 (param : nativeint)
        my_closure &my_alloc_region my_depth
        : float =
  let prim = %int_comp.`nativeint`.lt (param, 2n) in
  switch prim
    | 0 -> k
    | 1 -> k1
    where k1 =
      let prim_1 = %int_comp.`nativeint`.ne (param, 0n) in
      (switch prim_1
         | 0 -> ret (0x0p+0)
         | 1 -> k1
         where k1 =
           let prim_2 = %int_comp.`nativeint`.ne (param, 1n) in
           switch prim_2
             | 0 -> ret (0x1p+0)
             | 1 -> ret (0x1p+2))
    where k =
      let prim_1 = %int_comp.`nativeint`.ne (param, 2n) in
      (switch prim_1
         | 0 -> ret (0x1p+1)
         | 1 -> k
         where k =
           let prim_2 = %int_comp.`nativeint`.ne (param, 3n) in
           switch prim_2
             | 0 -> ret (0x1.8p+1)
             | 1 -> ret (0x1p+2))
in
let $map_ints_to_float_constants_1 =
  closure map_ints_to_float_constants_0_1 @map_ints_to_float_constants
    &toplevel
in
let $. = Block 0 ($map_ints_to_float_constants_1) in
goto ret ($.)
|}]

let map_tagged_ints_to_float_constants = function
  | 0 -> #0.
  | 1 -> #1.
  | 2 -> #2.
  | 3 -> #3.
  | _ -> #4.
;;
[%%expect_fexpr Simplify{|
let code map_tagged_ints_to_float_constants_1 deleted in
let $switch_block_5 = Float_array [|0x0p+0; 0x1p+0; 0x1p+1; 0x1.8p+1|] in
let code loopify(never) size(14) newer_version_of(map_tagged_ints_to_float_constants_1)
      map_tagged_ints_to_float_constants_1_1 (param : imm tagged)
        my_closure &my_alloc_region my_depth
        : float =
  let prim = %int_comp.unsigned.lt (3, param) in
  switch prim
    | 0 -> k
    | 1 -> ret (0x1p+2)
    where k =
      let arg = %array_load.`float` ($switch_block_5, param) in
      goto ret (arg)
in
let $map_tagged_ints_to_float_constants_4 =
  closure map_tagged_ints_to_float_constants_1_1
    @map_tagged_ints_to_float_constants &toplevel
in
let $. = Block 0 ($map_tagged_ints_to_float_constants_4) in
goto ret ($.)
|}]


let[@inline never] opaque_fun1 () = ()
let[@inline never] opaque_fun2 () = ()
let[@inline never] opaque_fun3 () = ()
let[@inline never] opaque_fun4 () = ()

let match_on_ints = function
  | #0n -> opaque_fun1 ()
  | #1n -> opaque_fun2 ()
  | #2n -> opaque_fun3 ()
  | #3n -> opaque_fun4 ()
  | _ -> ()
;;
[%%expect_fexpr Simplify{|
let code match_on_ints_6 deleted in
<<<<<<< HEAD
let opaque_fun4 = %block_load.[`0`] ($TOP6.) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.) in
let $match_on_ints_20 =
  closure match_on_ints_6_1 @match_on_ints &toplevel
and code loopify(never) size(88) newer_version_of(match_on_ints_6)
||||||| parent of e9ea169fd4 (rework lifted constants)
let opaque_fun4 = %block_load.[`0`] ($TOP6.camlTOP6) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.camlTOP5) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.camlTOP4) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.camlTOP3) in
let $camlTOP7__match_on_ints_20 =
  closure match_on_ints_6_1 @match_on_ints &toplevel
and code loopify(never) size(88) newer_version_of(match_on_ints_6)
=======
let opaque_fun4 = %block_load.[`0`] ($TOP6.camlTOP6) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.camlTOP5) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.camlTOP4) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.camlTOP3) in
<<<<<<< HEAD
let code loopify(never) size(88) newer_version_of(match_on_ints_6)
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
let code loopify(never) size(88) newer_version_of(match_on_ints_6)
=======
let $camlTOP7__match_on_ints_20 =
  closure match_on_ints_6_1 @match_on_ints &toplevel
and code loopify(never) size(88) newer_version_of(match_on_ints_6)
>>>>>>> eeedf095 (update tests)
      match_on_ints_6_1 (param : nativeint)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let opaque_fun1_1 =
    %project_value_slot.[match_on_ints].[opaque_fun1] ($match_on_ints_20)
  in
  let opaque_fun2_1 =
    %project_value_slot.[match_on_ints].[opaque_fun2] ($match_on_ints_20)
  in
  let opaque_fun3_1 =
    %project_value_slot.[match_on_ints].[opaque_fun3] ($match_on_ints_20)
  in
  let opaque_fun4_1 =
    %project_value_slot.[match_on_ints].[opaque_fun4] ($match_on_ints_20)
  in
  let prim = %int_comp.`nativeint`.lt (param, 2n) in
  switch prim
    | 0 -> k
    | 1 -> k1
    where k1 =
      let prim_1 = %int_comp.`nativeint`.ne (param, 0n) in
      (switch prim_1
         | 0 -> k1
         | 1 -> k2
         where k2 =
           let prim_2 = %int_comp.`nativeint`.ne (param, 1n) in
           (switch prim_2
              | 0 -> k2
              | 1 -> ret (0)
              where k2 =
                apply &my_alloc_region opaque_fun2_1 (0) -> ret)
         where k1 =
           apply &my_alloc_region opaque_fun1_1 (0) -> ret)
    where k =
      let prim_1 = %int_comp.`nativeint`.ne (param, 2n) in
      (switch prim_1
         | 0 -> k
         | 1 -> k1
         where k1 =
           let prim_2 = %int_comp.`nativeint`.ne (param, 3n) in
           (switch prim_2
<<<<<<< HEAD
              | 0 -> k1
              | 1 -> ret (0)
              where k1 =
                apply &my_alloc_region opaque_fun4_1 (0) -> ret)
         where k =
           apply &my_alloc_region opaque_fun3_1 (0) -> ret)
||||||| parent of e9ea169fd4 (rework lifted constants)
              | 0 -> k3
              | 1 -> k (0)
              where k3 =
                apply &my_alloc_region opaque_fun4_1 (0) -> k * k1)
         where k2 =
           apply &my_alloc_region opaque_fun3_1 (0) -> k * k1)
=======
              | 0 -> k3
              | 1 -> k (0)
              where k3 =
                apply &my_alloc_region opaque_fun4_1 (0) -> k * k1)
         where k2 =
           apply &my_alloc_region opaque_fun3_1 (0) -> k * k1)
<<<<<<< HEAD
and $camlTOP7__match_on_ints_20 =
  closure match_on_ints_6_1 @match_on_ints &toplevel
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
and $camlTOP7__match_on_ints_20 =
  closure match_on_ints_6_1 @match_on_ints &toplevel
=======
>>>>>>> eeedf095 (update tests)
  with {
    opaque_fun1 = opaque_fun1;
    opaque_fun2 = opaque_fun2;
    opaque_fun3 = opaque_fun3;
    opaque_fun4 = opaque_fun4
  }
in
let $. = Block 0 ($match_on_ints_20) in
goto ret ($.)
|}]


let match_on_tagged_ints = function
  | 0 -> opaque_fun1 ()
  | 1 -> opaque_fun2 ()
  | 2 -> opaque_fun3 ()
  | 3 -> opaque_fun4 ()
  | _ -> ()
;;
[%%expect_fexpr Simplify{|
let code match_on_tagged_ints_7 deleted in
<<<<<<< HEAD
let opaque_fun4 = %block_load.[`0`] ($TOP6.) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.) in
let $match_on_tagged_ints_23 =
  closure match_on_tagged_ints_7_1 @match_on_tagged_ints &toplevel
and code loopify(never) size(61) newer_version_of(match_on_tagged_ints_7)
||||||| parent of e9ea169fd4 (rework lifted constants)
let opaque_fun4 = %block_load.[`0`] ($TOP6.camlTOP6) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.camlTOP5) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.camlTOP4) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.camlTOP3) in
let $camlTOP8__match_on_tagged_ints_23 =
  closure match_on_tagged_ints_7_1 @match_on_tagged_ints &toplevel
and code loopify(never) size(61) newer_version_of(match_on_tagged_ints_7)
=======
let opaque_fun4 = %block_load.[`0`] ($TOP6.camlTOP6) in
let opaque_fun3 = %block_load.[`0`] ($TOP5.camlTOP5) in
let opaque_fun2 = %block_load.[`0`] ($TOP4.camlTOP4) in
let opaque_fun1 = %block_load.[`0`] ($TOP3.camlTOP3) in
<<<<<<< HEAD
let code loopify(never) size(61) newer_version_of(match_on_tagged_ints_7)
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
let code loopify(never) size(61) newer_version_of(match_on_tagged_ints_7)
=======
let $camlTOP8__match_on_tagged_ints_23 =
  closure match_on_tagged_ints_7_1 @match_on_tagged_ints &toplevel
and code loopify(never) size(61) newer_version_of(match_on_tagged_ints_7)
>>>>>>> eeedf095 (update tests)
      match_on_tagged_ints_7_1 (param : imm tagged)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let opaque_fun1_1 =
    %project_value_slot.[match_on_tagged_ints].[opaque_fun1]
      ($match_on_tagged_ints_23)
  in
  let opaque_fun2_1 =
    %project_value_slot.[match_on_tagged_ints].[opaque_fun2]
      ($match_on_tagged_ints_23)
  in
  let opaque_fun3_1 =
    %project_value_slot.[match_on_tagged_ints].[opaque_fun3]
      ($match_on_tagged_ints_23)
  in
  let opaque_fun4_1 =
    %project_value_slot.[match_on_tagged_ints].[opaque_fun4]
      ($match_on_tagged_ints_23)
  in
  let prim = %int_comp.unsigned.lt (3, param) in
  switch prim
    | 0 -> k
    | 1 -> ret (0)
    where k =
      ((let untagged = %untag_imm (param) in
        switch untagged
          | 0 -> k
          | 1 -> k1
          | 2 -> k2
          | 3 -> k3)
         where k3 =
           apply &my_alloc_region opaque_fun4_1 (0) -> ret
         where k2 =
<<<<<<< HEAD
           apply &my_alloc_region opaque_fun3_1 (0) -> ret
         where k1 =
           apply &my_alloc_region opaque_fun2_1 (0) -> ret
         where k =
           apply &my_alloc_region opaque_fun1_1 (0) -> ret)
||||||| parent of e9ea169fd4 (rework lifted constants)
           apply &my_alloc_region opaque_fun1_1 (0) -> k * k1)
=======
           apply &my_alloc_region opaque_fun1_1 (0) -> k * k1)
<<<<<<< HEAD
and $camlTOP8__match_on_tagged_ints_23 =
  closure match_on_tagged_ints_7_1 @match_on_tagged_ints &toplevel
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
and $camlTOP8__match_on_tagged_ints_23 =
  closure match_on_tagged_ints_7_1 @match_on_tagged_ints &toplevel
=======
>>>>>>> eeedf095 (update tests)
  with {
    opaque_fun1 = opaque_fun1;
    opaque_fun2 = opaque_fun2;
    opaque_fun3 = opaque_fun3;
    opaque_fun4 = opaque_fun4
  }
in
let $. = Block 0 ($match_on_tagged_ints_23) in
goto ret ($.)
|}]
