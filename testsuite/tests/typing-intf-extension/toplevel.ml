(* TEST
 expect;
*)

module M = [%intf];;
[%%expect{|
Line 1, characters 11-18:
1 | module M = [%intf];;
               ^^^^^^^
Error: "[%intf]" denotes the interface of the implementation being compiled.
       It can only be used in a .ml file.
|}];;
