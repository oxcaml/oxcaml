(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* The command png of lean_test: checks PNG files and prints a checksum of their
   pixels. The pixels are decoded from the file as written, so that the check
   covers the encoding of the file as well as the pixels that the program
   computed. Only what the client of the Mandelbrot test writes is decoded:
   8-bit RGB without interlacing, stored deflate blocks and rows without a
   filter. Any other file is reported as malformed. *)

exception Malformed of string

let malformed fmt =
  Printf.ksprintf (fun message -> raise (Malformed message)) fmt

let crc_table =
  Array.init 256 (fun n ->
      let c = ref n in
      for _ = 0 to 7 do
        c := if !c land 1 = 1 then 0xedb88320 lxor (!c lsr 1) else !c lsr 1
      done;
      !c)

let crc32 s =
  let c = ref 0xffffffff in
  String.iter
    (fun b -> c := crc_table.(!c lxor Char.code b land 0xff) lxor (!c lsr 8))
    s;
  !c lxor 0xffffffff

let adler32 s =
  let a = ref 1 and b = ref 0 in
  String.iter
    (fun c ->
      a := (!a + Char.code c) mod 65521;
      b := (!b + !a) mod 65521)
    s;
  (!b lsl 16) lor !a

let uint32_be s pos = Int32.to_int (String.get_int32_be s pos) land 0xffffffff

(* The data of a zlib stream (RFC 1950) whose deflate blocks are all stored (RFC
   1951, section 3.2.4). A stored block starts at a byte boundary when every
   block before it is stored. *)
let inflate_stored stream =
  let length = String.length stream in
  if length < 6 then malformed "the zlib stream is cut short";
  let cmf = Char.code stream.[0] and flg = Char.code stream.[1] in
  if cmf land 0x0f <> 8 || cmf lsr 4 > 7 || ((cmf * 256) + flg) mod 31 <> 0
  then malformed "the pixels are not a zlib stream of deflate data";
  if flg land 0x20 <> 0 then malformed "the zlib stream needs a dictionary";
  let data = Buffer.create length in
  let rec blocks pos =
    if pos + 5 > length then malformed "a deflate block is cut short";
    let header = Char.code stream.[pos] in
    let kind = (header lsr 1) land 3 in
    if kind <> 0
    then malformed "a deflate block of type %d, which is not decoded" kind;
    let size = String.get_uint16_le stream (pos + 1) in
    if String.get_uint16_le stream (pos + 3) <> size lxor 0xffff
    then malformed "a stored block has an inconsistent length";
    if pos + 5 + size > length then malformed "a stored block is cut short";
    Buffer.add_substring data stream (pos + 5) size;
    if header land 1 = 0 then blocks (pos + 5 + size) else pos + 5 + size
  in
  let pos = blocks 2 in
  if pos + 4 <> length
  then malformed "the zlib stream does not end after its checksum";
  let data = Buffer.contents data in
  if uint32_be stream pos <> adler32 data
  then malformed "the zlib stream has a wrong checksum";
  data

let signature = "\x89PNG\r\n\x1a\n"

(* The chunks of a PNG file: the contents of its IHDR chunk, if any, and the
   concatenation of its IDAT chunks. *)
let read_chunks data =
  if not (String.starts_with ~prefix:signature data)
  then malformed "no PNG signature";
  let length = String.length data in
  let rec chunks pos header idat =
    if pos + 12 > length
    then malformed "no IEND chunk"
    else
      let size = uint32_be data pos in
      let kind = String.sub data (pos + 4) 4 in
      if pos + 12 + size > length then malformed "chunk %s is cut short" kind;
      let body = String.sub data (pos + 8) size in
      if uint32_be data (pos + 8 + size) <> crc32 (kind ^ body)
      then malformed "chunk %s has a wrong CRC" kind;
      let next = pos + 12 + size in
      match kind with
      | "IHDR" -> chunks next (Some body) idat
      | "IDAT" ->
        Buffer.add_string idat body;
        chunks next header idat
      | "IEND" ->
        if next <> length then malformed "something after IEND";
        header, Buffer.contents idat
      | _ -> chunks next header idat
  in
  chunks (String.length signature) None (Buffer.create length)

(* The width, the height and the Adler-32 checksum of the pixels of a PNG
   file. *)
let pixels file =
  let data = In_channel.with_open_bin file In_channel.input_all in
  let header, idat = read_chunks data in
  let header =
    match header with
    | Some header when String.length header = 13 -> header
    | Some _ | None -> malformed "no IHDR chunk"
  in
  let width = uint32_be header 0 and height = uint32_be header 4 in
  if not (String.equal (String.sub header 8 5) "\008\002\000\000\000")
  then malformed "not 8-bit RGB without interlacing";
  let raw = inflate_stored idat in
  let stride = 3 * width in
  if String.length raw <> height * (stride + 1)
  then
    malformed "%d bytes of pixel rows; expected %d" (String.length raw)
      (height * (stride + 1));
  let rows = Buffer.create (height * stride) in
  for y = 0 to height - 1 do
    let row = y * (stride + 1) in
    if raw.[row] <> '\000'
    then malformed "row %d has filter %d" y (Char.code raw.[row]);
    Buffer.add_substring rows raw (row + 1) stride
  done;
  width, height, adler32 (Buffer.contents rows)

let main files =
  if files = []
  then (
    prerr_endline "usage: lean_test png FILE...";
    exit 2);
  List.iter
    (fun file ->
      match pixels file with
      | width, height, checksum ->
        Printf.printf "%s: %dx%d, Adler-32 of the pixels %d\n"
          (Filename.basename file) width height checksum
      | exception Malformed message ->
        Printf.eprintf "lean_test png: %s: %s\n" file message;
        exit 1
      | exception Sys_error message ->
        Printf.eprintf "lean_test png: %s\n" message;
        exit 1)
    files
