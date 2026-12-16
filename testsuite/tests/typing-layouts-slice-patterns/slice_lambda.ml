(* TEST
 flags = "-extension slice_rest -dlambda -dno-unique-ids";
 expect.opt;
*)

let sum = function [&| a; b |] -> a + b | _ -> 0
[%%expect{|
(let
  (sum =
     (function {nlocal = 0} param[#(#(?, int64), nativeint)] : int
       (if
         (%nativeint#_notequal
           (unboxed_product_field 1 #(#(?, int64), nativeint) param) #2n)
         0
         (let
           (a =o?
              ((get_ptr ?)
                (make_unboxed_product #(?, int64)
                  (unboxed_product_field 0 #(?, int64)
                    (unboxed_product_field 0 #(#(?, int64), nativeint) param))
                  (unboxed_product_field 1 #(?, int64)
                    (unboxed_product_field 0 #(#(?, int64), nativeint) param))))
            b =o?
              ((get_ptr ?)
                (make_unboxed_product #(?, int64)
                  (unboxed_product_field 0 #(?, int64)
                    (unboxed_product_field 0 #(#(?, int64), nativeint) param))
                  (idx_array_advance int int
                    (unboxed_product_field 1 #(?, int64)
                      (unboxed_product_field 0 #(#(?, int64), nativeint)
                        param))
                    1))))
           (%int_add a b)))))
  (makeblock 0 sum))
val sum : int slice -> int = <fun>
|}]

let sum_imm = function [&: a; b :] -> a + b | _ -> 0
[%%expect{|
(let
  (sum_imm =
     (function {nlocal = 0} param[#(#(?, int64), nativeint)] : int
       (if
         (%nativeint#_notequal
           (unboxed_product_field 1 #(#(?, int64), nativeint) param) #2n)
         0
         (%int_add
           ((get_ptr_imm ?)
             (make_unboxed_product #(?, int64)
               (unboxed_product_field 0 #(?, int64)
                 (unboxed_product_field 0 #(#(?, int64), nativeint) param))
               (unboxed_product_field 1 #(?, int64)
                 (unboxed_product_field 0 #(#(?, int64), nativeint) param))))
           ((get_ptr_imm ?)
             (make_unboxed_product #(?, int64)
               (unboxed_product_field 0 #(?, int64)
                 (unboxed_product_field 0 #(#(?, int64), nativeint) param))
               (idx_array_advance int int
                 (unboxed_product_field 1 #(?, int64)
                   (unboxed_product_field 0 #(#(?, int64), nativeint) param))
                 1)))))))
  (makeblock 0 sum_imm))
val sum_imm : int slice_imm -> int = <fun>
|}]

(* The first and third cases are tested together, since the second case,
   which has a different shape, matches no slice that they match *)
let across = function
  | [&| 0; .. |] -> 0
  | [&| 1; _ |] -> 1
  | [&| 2; .. |] -> 2
  | _ -> 3
[%%expect{|
(let
  (across =
     (function {nlocal = 0} param[#(#(?, int64), nativeint)] : int
       (catch
         (catch
           (if
             (%nativeint#_greaterequal
               (unboxed_product_field 1 #(#(?, int64), nativeint) param) #1n)
             (let
               (*match* =o?
                  ((get_ptr ?)
                    (make_unboxed_product #(?, int64)
                      (unboxed_product_field 0 #(?, int64)
                        (unboxed_product_field 0 #(#(?, int64), nativeint)
                          param))
                      (unboxed_product_field 1 #(?, int64)
                        (unboxed_product_field 0 #(#(?, int64), nativeint)
                          param)))))
               (if (isout 2 *match*) (exit 11)
                 (switch* *match*
                  case int 0: 0
                  case int 1: (exit 11)
                  case int 2: 2)))
             (exit 11))
          with (11)
           (if
             (%nativeint#_notequal
               (unboxed_product_field 1 #(#(?, int64), nativeint) param) #2n)
             (exit 10)
             (let
               (*match* =o?
                  ((get_ptr ?)
                    (make_unboxed_product #(?, int64)
                      (unboxed_product_field 0 #(?, int64)
                        (unboxed_product_field 0 #(#(?, int64), nativeint)
                          param))
                      (unboxed_product_field 1 #(?, int64)
                        (unboxed_product_field 0 #(#(?, int64), nativeint)
                          param)))))
               (if (%int_notequal *match* 1) (exit 10) 1))))
        with (10) 3)))
  (makeblock 0 across))
val across : int slice -> int = <fun>
|}]
