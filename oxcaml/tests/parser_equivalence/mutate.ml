(* Mutations of token sequences and of texts. *)

open Parser_token

let random_token rs =
  let names = Array.of_list Tok.all_names in
  let n = names.(Random.State.int rs (Array.length names)) in
  Tok.make n (Random.State.int rs (Tok.variants n))

(* One random mutation of a token sequence; [other] is another sequence, for
   splicing. *)
let tokens rs ~other (toks : token array) =
  let n = Array.length toks in
  let pos () = Random.State.int rs (max 1 n) in
  let sub a i len =
    let i = min i (Array.length a) in
    Array.sub a i (max 0 (min len (Array.length a - i)))
  in
  if n = 0
  then [| random_token rs |]
  else
    match Random.State.int rs 7 with
    | 0 -> Shrink.remove toks (pos ()) 1
    | 1 ->
      let i = pos () in
      Array.concat [sub toks 0 i; [| random_token rs |]; sub toks i n]
    | 2 ->
      let a = Array.copy toks in
      a.(pos ()) <- random_token rs;
      a
    | 3 ->
      let a = Array.copy toks in
      let i = Random.State.int rs (max 1 (n - 1)) in
      if i + 1 < n
      then begin
        let x = a.(i) in
        a.(i) <- a.(i + 1);
        a.(i + 1) <- x
      end;
      a
    | 4 ->
      (* Duplicate a subsequence. *)
      let i = pos () in
      let len = 1 + Random.State.int rs 5 in
      Array.concat [sub toks 0 (i + len); sub toks i len; sub toks (i + len) n]
    | 5 ->
      (* Remove a subsequence. *)
      let i = pos () in
      let len = 1 + Random.State.int rs 5 in
      Shrink.remove toks i (min len (n - i))
    | _ ->
      (* Splice a subsequence of another sequence. *)
      let m = Array.length other in
      if m = 0
      then toks
      else
        let j = Random.State.int rs m in
        let len = 1 + Random.State.int rs 8 in
        let i = pos () in
        Array.concat [sub toks 0 i; sub other j len; sub toks i n]

(* Texts are mutated as sequences of lexemes, each with the blanks and comments
   that follow it, so that mutations keep the layout around them. *)
let lexemes text =
  let lexbuf = Lexing.from_string text in
  Lexer.init ();
  Lexer.reset_syntax_mode ();
  let starts = ref [] in
  (try
     let rec loop () =
       match Lexer.token_with_comments lexbuf with
       | EOF -> ()
       | _ ->
         starts := lexbuf.lex_start_p.pos_cnum :: !starts;
         loop ()
     in
     loop ()
   with _ -> ());
  let starts = (0 :: List.rev !starts) @ [String.length text] in
  let rec cut = function
    | a :: (b :: _ as rest) ->
      if b > a then String.sub text a (b - a) :: cut rest else cut rest
    | _ -> []
  in
  Array.of_list (cut starts)

let insertions =
  [| "(** doc *)";
     "(* comment *)";
     "\n\n";
     "\n";
     "(** *)";
     "(**/**)";
     "(**  doc\n  *)";
     " "
  |]

let text rs ~other lx =
  let n = Array.length lx in
  let pos () = Random.State.int rs (max 1 n) in
  let insert i s =
    Array.concat [Array.sub lx 0 i; [| s |]; Array.sub lx i (n - i)]
  in
  match Random.State.int rs 6 with
  | 0 | 1 ->
    let s = insertions.(Random.State.int rs (Array.length insertions)) in
    insert (pos ()) (if s = "\n" || s = "\n\n" || s = " " then s else s ^ "\n")
  | 2 when n > 0 -> Shrink.remove lx (pos ()) 1
  | 3 when n > 1 ->
    let a = Array.copy lx in
    let i = Random.State.int rs (n - 1) in
    let x = a.(i) in
    a.(i) <- a.(i + 1);
    a.(i + 1) <- x;
    a
  | 4 when Array.length other > 0 ->
    insert (pos ()) other.(Random.State.int rs (Array.length other))
  | _ -> insert (pos ()) (Tok.text (random_token rs) ^ " ")
