(* TEST
 flags = "-I ${ocamlsrcdir}/utils";
 include ocamlcommon;
 expect;
*)

(* [Structured_mangling.encode] and [Structured_mangling.Parse.decode] are
   documented as an inverse pair, and both are exposed solely so that they
   can be tested. These are those tests.

   The interesting property is that encoding is lossless for arbitrary
   byte strings: symbol names derive from source identifiers and file
   names, so the encoder has to survive anything the filesystem and the
   lexer will hand it, not just ASCII. *)

module SM = Structured_mangling

let utf8 cp =
  let b = Buffer.create 4 in
  Buffer.add_utf_8_uchar b (Uchar.of_int cp);
  Buffer.contents b

let hex s =
  String.concat ""
    (List.init (String.length s) (fun i ->
       Printf.sprintf "%02x" (Char.code s.[i])))

(* Reports only failures, so a passing group prints nothing and the
   expected output stays readable. *)
let roundtrip s =
  let buf = Buffer.create 32 in
  SM.encode buf s;
  let enc = Buffer.contents buf in
  match SM.Parse.decode enc 0 with
  | Some (back, n) when String.equal back s && n = String.length enc -> ()
  | Some (back, n) ->
    Format.printf "%S (%s): decoded %S (%s), consumed %d of %d, enc %S@."
      s (hex s) back (hex back) n (String.length enc) enc
  | None ->
    Format.printf "%S (%s): decode returned None, enc %S@." s (hex s) enc

let group name cases =
  List.iter roundtrip cases;
  Format.printf "%s: %d cases@." name (List.length cases)
;;
[%%expect {|
module SM = Structured_mangling
val utf8 : int -> string = <fun>
val hex : String.t -> string = <fun>
val roundtrip : String.t -> unit = <fun>
val group : string -> String.t list -> unit = <fun>
|}]

(* Ordinary identifiers. *)
let () =
  group "ascii"
    [ "a"; "abc"; "Foo"; "foo_bar"; "x1"; "_"; "__";
      "CamlinternalFormat"; "Stdlib__Buffer" ]
;;
[%%expect {|
ascii: 9 cases
|}]

(* The encoding is length-prefixed and has a [u] flag, so strings that
   look like a length or like the flag are worth pinning down. *)
let () =
  group "prefix-ambiguous"
    [ "1"; "12"; "1a"; "u"; "u1"; "uu"; "0"; "99bottles";
      "12345678901234567890" ]
;;
[%%expect {|
prefix-ambiguous: 9 cases
|}]

(* Every byte, including those that cannot appear in valid UTF-8. *)
let () =
  group "all-bytes"
    (List.init 256 (fun i -> String.make 1 (Char.chr i)))
;;
[%%expect {|
all-bytes: 256 cases
|}]

(* Two and three byte UTF-8 sequences. *)
let () =
  group "utf8-bmp"
    [ utf8 0xE9; utf8 0xFF; utf8 0x100; utf8 0x4E2D; utf8 0x6F22;
      utf8 0xFFFD; "caf" ^ utf8 0xE9; utf8 0x3BB ^ "_term" ]
;;
[%%expect {|
utf8-bmp: 8 cases
|}]

(* Four byte sequences. [Char.chr] cannot represent these code points,
   so an encoder that reached for it would raise or truncate here. *)
let () =
  group "utf8-supplementary"
    [ utf8 0x10000; utf8 0x1F600; utf8 0x1D11E; utf8 0x20BB7;
      utf8 0x10FFFF; "a" ^ utf8 0x1F600 ^ "b";
      utf8 0x1F600 ^ utf8 0x1F601 ]
;;
[%%expect {|
utf8-supplementary: 7 cases
|}]

(* Byte strings that are not valid UTF-8 at all. *)
let () =
  group "invalid-utf8"
    [ "\xff"; "\xc0\xaf"; "\xed\xa0\x80"; "\xe6\xbc"; "a\xffb";
      "\x80\x81\x82" ]
;;
[%%expect {|
invalid-utf8: 6 cases
|}]

(* Chunk positions are encoded in base 26, so lengths either side of 26
   exercise the carry. *)
let () =
  group "lengths"
    (List.map (fun n -> String.make n 'a')
       [ 1; 25; 26; 27; 51; 52; 53; 100; 676; 677 ])
;;
[%%expect {|
lengths: 10 cases
|}]

(* A single non-ASCII byte at every position of an ASCII run. *)
let () =
  let cases =
    List.concat_map
      (fun len ->
         List.init len (fun pos ->
           String.init len (fun i -> if i = pos then '\xe9' else 'a')))
      [ 1; 2; 25; 26; 27 ]
  in
  group "escape-positions" cases
;;
[%%expect {|
escape-positions: 81 cases
|}]

(* The empty string encodes to "0", which [decode] then rejects, so the
   pair is not inverse here. Pinned as current behaviour rather than
   asserted as correct. *)
let () = roundtrip ""
;;
[%%expect {|
"" (): decode returned None, enc "0"
|}]

(* [Partial_function] carries a [string option] file name, but encoding
   maps [None] and [Some ""] to the same bytes
   (Option.value ~default:""), and decoding maps "" back to [None]. So
   [Some ""] is not representable. Also pinned, not asserted. *)
let encode_loc file_opt line col =
  let b = Buffer.create 32 in
  SM.encode b
    (Printf.sprintf "%s_%d_%d" (Option.value ~default:"" file_opt) line col);
  Buffer.contents b

let () =
  Format.printf "None      -> %S@." (encode_loc None 10 5);
  Format.printf "Some \"\"   -> %S@." (encode_loc (Some "") 10 5);
  Format.printf "Some file -> %S@." (encode_loc (Some "a_b.ml") 10 5)
;;
[%%expect {|
val encode_loc : string option -> int -> int -> string = <fun>
None      -> "5_10_5"
Some ""   -> "5_10_5"
Some file -> "u14D2e_a_bml_10_5"
|}]
