(* TEST
 include ocamlcommon;
 include ocamloptcomp;
 {
   native;
 }{
   bytecode;
 }
*)

(* Check the compiler's encoder for layout blocks,
   [Cmm_helpers.mixed_block_layout_words], against an independent
   decoder: the scan words must describe exactly the given words, and
   be in the canonical form which the runtime requires. Then check its
   choice of header format, [Mixed_block_shape.layout_word], and its
   encoders for the header and for a layout word which is a scan word,
   in the same way. *)

let mask_bits = 58
let repeat_max = 58

let bit word b = Nativeint.(logand (shift_right_logical word b) 1n) = 1n
let repeat word = Nativeint.(to_int (shift_right_logical word mask_bits))

(* Whether user word [i] is unscannable, according to [words]. *)
let decode words i =
  let k = Array.length words in
  if i < k * mask_bits
  then bit words.(i / mask_bits) (i mod mask_bits)
  else
    let last = words.(k - 1) in
    let n = repeat last in
    n > 0 && bit last (mask_bits - n + ((i - (k * mask_bits)) mod n))

let fail fmt =
  Printf.ksprintf (fun s -> print_endline ("FAIL: " ^ s); exit 1) fmt

(* [most_words], if given, is a number of scan words known to be
   enough for [unscannable]. *)
let check ?most_words name unscannable =
  let len = Array.length unscannable in
  let words =
    Array.of_list (Cmm_helpers.mixed_block_layout_words ~unscannable)
  in
  let k = Array.length words in
  if k = 0 then fail "%s: no scan words" name;
  Array.iteri
    (fun i u ->
      if decode words i <> u then fail "%s: word %d of %d" name i len)
    unscannable;
  Array.iteri
    (fun j w ->
      if j < k - 1 && repeat w <> 0
      then fail "%s: repeat in scan word %d of %d" name j k)
    words;
  let n = repeat words.(k - 1) in
  if n > repeat_max then fail "%s: repeat %d" name n;
  if len <= k * mask_bits <> (n = 0)
  then fail "%s: %d words, %d scan words, repeat %d" name len k n;
  if n = 0
  then begin
    if len <= (k - 1) * mask_bits
    then fail "%s: %d scan words for %d words" name k len;
    for i = len to (k * mask_bits) - 1 do
      if not (decode words i) then fail "%s: zero bit past the end" name
    done
  end;
  match most_words with
  | Some most when k > most ->
    fail "%s: %d scan words, but %d would do" name k most
  | Some _ | None -> ()

(* The header: a 16-bit scan mask, a 4-bit repeat and a 2-bit format. *)
let header_mask_bits = 16
let header_mask reserved = Nativeint.of_int (reserved land 0xffff)
let header_repeat reserved = (reserved lsr 16) land 0xf
let header_format reserved = reserved lsr 20

(* Whether a mask of [bits] bits with a repeat of [n] can describe
   [unscannable]: every word beyond the mask is as the word [n] before
   it. *)
let repeats unscannable ~bits n =
  let ok = ref true in
  for i = bits to Array.length unscannable - 1 do
    if unscannable.(i) <> unscannable.(i - n) then ok := false
  done;
  !ok

let exists_repeat unscannable ~bits ~max =
  List.exists (repeats unscannable ~bits) (List.init max (fun n -> n + 1))

(* Check a mask of [bits] bits, whose bit [b] is [mask_bit b], and its
   repeat [n]: the repeat is only for a block longer than the mask, it
   is the smallest which will do, and mask bits beyond the end of the
   block are ones. *)
let check_mask name what unscannable ~bits ~mask_bit ~n =
  let len = Array.length unscannable in
  if len <= bits <> (n = 0)
  then fail "%s: %s: %d words, repeat %d" name what len n;
  if n > 0 && not (repeats unscannable ~bits n)
  then fail "%s: %s: repeat %d is wrong" name what n;
  for m = 1 to n - 1 do
    if repeats unscannable ~bits m
    then fail "%s: %s: repeat %d, but %d would do" name what n m
  done;
  for b = 0 to bits - 1 do
    if b >= len && not (mask_bit b)
    then fail "%s: %s: zero bit %d past the end" name what b
  done

let check_format name unscannable =
  let len = Array.length unscannable in
  let inline_fits =
    len <= header_mask_bits
    || exists_repeat unscannable ~bits:header_mask_bits ~max:15
  in
  let extended_bits = header_mask_bits + mask_bits in
  let extended_fits =
    len <= extended_bits
    || exists_repeat unscannable ~bits:extended_bits ~max:repeat_max
  in
  let needs = Mixed_block_shape.needs_layout_word ~unscannable in
  match Mixed_block_shape.layout_word ~unscannable with
  | None ->
    if needs then fail "%s: no layout word, but one is needed" name;
    let reserved =
      Mixed_block_shape.inline_reserved ~unscannable:(Array.get unscannable)
        ~wosize:len
    in
    if not (Array.exists Fun.id unscannable)
    then begin
      if reserved <> 0 then fail "%s: all scannable, reserved %d" name reserved
    end
    else begin
      if not inline_fits then fail "%s: inline does not fit" name;
      if header_format reserved <> 1
      then fail "%s: format %d, not inline" name (header_format reserved);
      let mask = header_mask reserved in
      let n = header_repeat reserved in
      Array.iteri
        (fun i u ->
          let decoded =
            if i < header_mask_bits
            then bit mask i
            else
              n > 0
              && bit mask
                   (header_mask_bits - n + ((i - header_mask_bits) mod n))
          in
          if decoded <> u then fail "%s: inline: word %d of %d" name i len)
        unscannable;
      check_mask name "inline" unscannable ~bits:header_mask_bits
        ~mask_bit:(bit mask) ~n
    end
  | Some (Scan_word word) ->
    if not needs then fail "%s: scan word, but none is needed" name;
    if inline_fits then fail "%s: scan word, but inline fits" name;
    if not extended_fits then fail "%s: scan word does not fit" name;
    let reserved = Mixed_block_shape.extended_reserved ~unscannable in
    if header_format reserved <> 2
    then fail "%s: format %d, not extended" name (header_format reserved);
    if header_repeat reserved <> 0 then fail "%s: repeat in the header" name;
    let mask = header_mask reserved in
    let n = repeat word in
    if n > repeat_max then fail "%s: scan word: repeat %d" name n;
    Array.iteri
      (fun i u ->
        let decoded =
          if i < header_mask_bits
          then bit mask i
          else if i < extended_bits
          then bit word (i - header_mask_bits)
          else n > 0 && bit word (mask_bits - n + ((i - extended_bits) mod n))
        in
        if decoded <> u then fail "%s: extended: word %d of %d" name i len)
      unscannable;
    (* The header's mask, then the scan word's. *)
    check_mask name "extended" unscannable ~bits:extended_bits
      ~mask_bit:(fun b ->
        if b < header_mask_bits
        then bit mask b
        else bit word (b - header_mask_bits))
      ~n
  | Some (Layout_block words) ->
    if not needs then fail "%s: layout block, but none is needed" name;
    if inline_fits then fail "%s: layout block, but inline fits" name;
    if extended_fits then fail "%s: layout block, but a scan word fits" name;
    if words <> Cmm_helpers.mixed_block_layout_words ~unscannable
    then fail "%s: layout block: different scan words" name

let check ?most_words name unscannable =
  check ?most_words name unscannable;
  check_format name unscannable

let () =
  Random.init 42;
  for _ = 1 to 2000 do
    let len = 1 + Random.int (if Random.bool () then 70 else 400) in
    (* arbitrary *)
    check "random" (Array.init len (fun _ -> Random.bool ()));
    (* mostly scannable, or mostly not *)
    let rare = Random.bool () in
    check "sparse"
      (Array.init len (fun _ -> if Random.int 40 = 0 then rare else not rare));
    (* a run of scannable words, then unscannable words to the end
       of the block *)
    let prefix = Random.int len in
    check "prefix" (Array.init len (fun i -> i >= prefix))
      ~most_words:((prefix / mask_bits) + 1);
    (* an arbitrary start, then a pattern repeated to the end: scan
       words which reach one period into the pattern are enough *)
    let period = 1 + Random.int repeat_max in
    let start = Random.int len in
    let pattern = Array.init period (fun _ -> Random.bool ()) in
    let head = Array.init start (fun _ -> Random.bool ()) in
    check "periodic"
      (Array.init len (fun i ->
           if i < start then head.(i) else pattern.((i - start) mod period)))
      ~most_words:((start + period + mask_bits - 1) / mask_bits)
  done;
  print_endline "OK"
