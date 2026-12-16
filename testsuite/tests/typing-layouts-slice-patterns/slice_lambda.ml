(* TEST
 flags = "-dlambda -dno-unique-ids";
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
