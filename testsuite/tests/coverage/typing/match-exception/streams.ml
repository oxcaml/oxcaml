(* TEST
 oxpect;
*)

(* From testsuite/tests/match-exception/streams.ml: the items of it that reach
   code in typing/ that no other coverage test reaches, converted to oxpect.
   *)

let rec iter_stream_match f s =
  match stream_get s
  with exception End_of_stream -> ()
  | (x, s') ->
    begin
      f x;
      iter_stream_match f s'
    end
[%%expect.error {|
File "_", line 1, characters 8-18:
Error: Unbound value stream_get
|}]
