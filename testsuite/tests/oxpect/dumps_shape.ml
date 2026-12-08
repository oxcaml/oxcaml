(* TEST
 flags = "-dshape";
 oxpect;
*)

(* -dshape gives the items' shapes, as the toplevel prints them: their uids
   have no unit name. *)

module A = struct
  type t = T
end
[%%expect.dump {|
{
 "A"[module] ->
   {<.2>
    "t"[type] -> {<.0>
                  "T"[constructor] -> {<.1>};
                  };
    };
 }
|}]

module A = struct
  let x = 1
end
[%%expect.dump {|
{
 "A"[module] -> {<.4>
                 "x"[value] -> <.3>;
                 };
 }
|}]
