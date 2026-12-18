(* TEST
 flags = "-extension runtime_metaprogramming -extension comprehensions";
 expect;
 expect.opt;
*)

(* disallowed usages of continue_: *)

(* continue statements must be in a loop *)

let x = continue_;;
[%%expect{|
Line 1, characters 8-17:
1 | let x = continue_;;
            ^^^^^^^^^
Error: continue_ cannot be used outside of a loop
|}]

let x =
  for i = 0 to 10 do () done;
  continue_;
  for i = 0 to 10 do () done
[%%expect{|
Line 3, characters 2-11:
3 |   continue_;
      ^^^^^^^^^
Error: continue_ cannot be used outside of a loop
|}]

let x =
  let f () = () in
  f continue_
[%%expect{|
Line 3, characters 4-13:
3 |   f continue_
        ^^^^^^^^^
Error: continue_ cannot be used outside of a loop
|}]

let x =
  while continue_ do
    ()
  done
[%%expect{|
Line 2, characters 8-17:
2 |   while continue_ do
            ^^^^^^^^^
Error: continue_ cannot be used outside of a loop
|}]

(* continue statements are typed as 'a *)

let x =
  for i = 0 to 10 do
    if i > 3
    then (continue_; Format.printf "unreachable@.")
    else ()
  done
[%%expect{|
Line 4, characters 10-19:
4 |     then (continue_; Format.printf "unreachable@.")
              ^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)

val x : unit = ()
|}]

let x =
  for i = 0 to 10 do
    Format.printf "hello@.";
    continue_
  done
[%%expect{|
Line 4, characters 4-13:
4 |     continue_
        ^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
hello

val x : unit = ()
|}]

let x =
  for i = 0 to 10 do
    let open Stdlib in continue_
  done
[%%expect{|
Line 3, characters 23-32:
3 |     let open Stdlib in continue_
                           ^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)

val x : unit = ()
|}]

(* continue statements cannot be in a closure *)

let x =
  for i = 0 to 10 do
    let f () = continue_ in
    f ()
  done
[%%expect{|
Line 3, characters 15-24:
3 |     let f () = continue_ in
                   ^^^^^^^^^
Error: continue_ cannot be used inside a function (at line 3, characters 10-24).
|}]

let x =
  for i = 0 to 10 do
    Array.iter (fun _ -> continue_) [| 1 ; 2 |]
  done
[%%expect{|
Line 3, characters 25-34:
3 |     Array.iter (fun _ -> continue_) [| 1 ; 2 |]
                             ^^^^^^^^^
Error: continue_ cannot be used inside a function (at line 3, characters 15-35).
|}]

let x =
  for i = 0 to 10 do
    ignore (lazy continue_)
  done
[%%expect{|
Line 3, characters 17-26:
3 |     ignore (lazy continue_)
                     ^^^^^^^^^
Error: continue_ cannot be used inside a lazy expression (at line 3, characters 11-27).
|}]

let x =
  for i = 0 to 10 do
    let (let*) x f = f x in
    let* y = 0 in
    continue_
  done
;;
[%%expect {|
Line 5, characters 4-13:
5 |     continue_
        ^^^^^^^^^
Error: continue_ cannot be used inside a letop (at lines 4-5, characters 4-13).
|}]

module type S = sig module F () : sig end end

let x =
  for i = 0 to 10 do
    ignore (module struct module F () = struct let () = continue_ end end : S)
  done
[%%expect {|
module type S = sig module F : functor () -> sig end end
Line 5, characters 56-65:
5 |     ignore (module struct module F () = struct let () = continue_ end end : S)
                                                            ^^^^^^^^^
Error: continue_ cannot be used inside a functor (at line 5, characters 35-69).
|}]

#syntax quotations on

let f g =
  for i = 0 to 10 do
    g <[ continue_ ]>
  done
[%%expect {|
Line 3, characters 9-18:
3 |     g <[ continue_ ]>
             ^^^^^^^^^
Error: continue_ cannot be used inside a quoted expression (at line 3, characters 6-21).
|}]

#syntax quotations off

let f g =
  for i = 0 to 10 do
    g (object val v : unit = continue_ end)
  done
[%%expect {|
Line 3, characters 29-38:
3 |     g (object val v : unit = continue_ end)
                                 ^^^^^^^^^
Error: continue_ cannot be used inside an object (at line 3, characters 6-43).
|}]

class d () = object end

let f () =
  for i = 0 to 10 do
    let module M = struct class c = d continue_ end in ()
  done
[%%expect {|
class d : unit -> object  end
>> Fatal error: Loop_label_map.find: missing label
Uncaught exception: Misc.Fatal_error

|}]


let f () =
  for i = 0 to 10 do
    ignore [ continue_ for _ in [1; 2; 3] ]
  done
[%%expect {|
>> Fatal error: Loop_label_map.find: missing label
Uncaught exception: Misc.Fatal_error

|}]

(* allowed usages of continue_: *)

(* TODO: add test cases here once translcore is implemented *)

(* while true loops with a continue are still typed as 'a *)

let x () : 'a =
  while true do
    ignore (continue_)
  done
;;
[%%expect{|
val x : unit -> 'a = <fun>
|}]
