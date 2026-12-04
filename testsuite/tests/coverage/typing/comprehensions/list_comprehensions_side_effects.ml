(* TEST
 flags = "-extension comprehensions";
 oxpect;
*)

(* From testsuite/tests/comprehensions/list_comprehensions_side_effects.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, converted to oxpect. *)

(******************************************************************************)
(**** Test the order of evaluation ****)

let say fmt =
  Printf.kfprintf (fun stdout -> Printf.fprintf stdout "\n") stdout fmt

let show_list show_item xs =
  xs
  |> List.map show_item
  |> String.concat "; "
  |> surround "[" "]"
[%%expect.error {|
File "_", line 4, characters 5-13:
Error: Unbound value surround
|}]

let out3 (i, j, k) = say "  %d, %d, %d;" i j k;;

let report out f =
  let result = f () in
  say "";
  say "result = [";
  List.iter out result;
  say "]"
;;

report out3 (fun () ->
  [ begin
      say ">>> i = %d, j = %d, k = %d" i j k;
      i, j, k
    end
      for i = (say "first (from)"; 0) to (say "second (to)"; 3)
      and j in (say "third (in)"; [10;20;30])
      when (say "> i = %d, j = %d | when even i" i j; i mod 2 = 0)
      for k = (say ">> first (from)"; -1) downto (say ">> second (to)"; -3)
  ]
)
[%%expect.output {|
first (from)
second (to)
third (in)
> i = 0, j = 10 | when even i
>> first (from)
>> second (to)
>>> i = 0, j = 10, k = -1
>>> i = 0, j = 10, k = -2
>>> i = 0, j = 10, k = -3
> i = 0, j = 20 | when even i
>> first (from)
>> second (to)
>>> i = 0, j = 20, k = -1
>>> i = 0, j = 20, k = -2
>>> i = 0, j = 20, k = -3
> i = 0, j = 30 | when even i
>> first (from)
>> second (to)
>>> i = 0, j = 30, k = -1
>>> i = 0, j = 30, k = -2
>>> i = 0, j = 30, k = -3
> i = 1, j = 10 | when even i
> i = 1, j = 20 | when even i
> i = 1, j = 30 | when even i
> i = 2, j = 10 | when even i
>> first (from)
>> second (to)
>>> i = 2, j = 10, k = -1
>>> i = 2, j = 10, k = -2
>>> i = 2, j = 10, k = -3
> i = 2, j = 20 | when even i
>> first (from)
>> second (to)
>>> i = 2, j = 20, k = -1
>>> i = 2, j = 20, k = -2
>>> i = 2, j = 20, k = -3
> i = 2, j = 30 | when even i
>> first (from)
>> second (to)
>>> i = 2, j = 30, k = -1
>>> i = 2, j = 30, k = -2
>>> i = 2, j = 30, k = -3
> i = 3, j = 10 | when even i
> i = 3, j = 20 | when even i
> i = 3, j = 30 | when even i

result = [
  0, 10, -1;
  0, 10, -2;
  0, 10, -3;
  0, 20, -1;
  0, 20, -2;
  0, 20, -3;
  0, 30, -1;
  0, 30, -2;
  0, 30, -3;
  2, 10, -1;
  2, 10, -2;
  2, 10, -3;
  2, 20, -1;
  2, 20, -2;
  2, 20, -3;
  2, 30, -1;
  2, 30, -2;
  2, 30, -3;
]
|}]
