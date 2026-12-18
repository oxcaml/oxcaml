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

(* Writes the picture computed by the Lean module [Mandel] to a PNG file. The
   file is assembled here, with the pixels stored uncompressed. *)

let crc_table =
  Array.init 256 (fun n ->
      let c = ref n in
      for _ = 0 to 7 do
        c := if !c land 1 = 1 then 0xedb88320 lxor (!c lsr 1) else !c lsr 1
      done;
      !c)

let crc32 bytes =
  let c = ref 0xffffffff in
  Bytes.iter
    (fun b -> c := crc_table.(!c lxor Char.code b land 0xff) lxor (!c lsr 8))
    bytes;
  !c lxor 0xffffffff

let adler32 bytes =
  let a = ref 1 and b = ref 0 in
  Bytes.iter
    (fun c ->
      a := (!a + Char.code c) mod 65521;
      b := (!b + !a) mod 65521)
    bytes;
  (!b lsl 16) lor !a

let chunk out kind data =
  let body = Bytes.cat (Bytes.of_string kind) data in
  let header = Bytes.create 4 in
  Bytes.set_int32_be header 0 (Int32.of_int (Bytes.length data));
  let crc = Bytes.create 4 in
  Bytes.set_int32_be crc 0 (Int32.of_int (crc32 body));
  List.iter (fun bytes -> output_bytes out bytes) [header; body; crc]

(* A zlib stream of stored blocks, each of at most 65535 bytes. *)
let zlib_stored raw =
  let buffer = Buffer.create (Bytes.length raw + 1024) in
  Buffer.add_string buffer "\x78\x01";
  let length = Bytes.length raw in
  let rec blocks pos =
    let size = min 65535 (length - pos) in
    let last = pos + size >= length in
    Buffer.add_uint8 buffer (if last then 1 else 0);
    Buffer.add_uint16_le buffer size;
    Buffer.add_uint16_le buffer (size lxor 0xffff);
    Buffer.add_subbytes buffer raw pos size;
    if not last then blocks (pos + size)
  in
  blocks 0;
  Buffer.add_int32_be buffer (Int32.of_int (adler32 raw));
  Buffer.to_bytes buffer

let write_png file ~width ~height rgb =
  let stride = 3 * width in
  (* Each row is preceded by its filter type: 0, meaning no filter. *)
  let raw = Bytes.make (height * (stride + 1)) '\000' in
  for y = 0 to height - 1 do
    Bytes.blit rgb (y * stride) raw ((y * (stride + 1)) + 1) stride
  done;
  let header = Bytes.create 13 in
  Bytes.set_int32_be header 0 (Int32.of_int width);
  Bytes.set_int32_be header 4 (Int32.of_int height);
  Bytes.set_uint8 header 8 8;
  Bytes.set_uint8 header 9 2;
  Bytes.set_uint8 header 10 0;
  Bytes.set_uint8 header 11 0;
  Bytes.set_uint8 header 12 0;
  Out_channel.with_open_bin file (fun out ->
      output_string out "\x89PNG\r\n\x1a\n";
      chunk out "IHDR" header;
      chunk out "IDAT" (zlib_stored raw);
      chunk out "IEND" Bytes.empty)

let render name file ~width ~height compute =
  let start = Unix.gettimeofday () in
  let pixels = compute () in
  let seconds = Unix.gettimeofday () -. start in
  let rgb = Lean_types.Byte_array.to_bytes pixels in
  if Bytes.length rgb <> 3 * width * height
  then
    failwith
      (Printf.sprintf "%s %dx%d returned %d RGB bytes; expected 3*%d*%d=%d" name
         width height (Bytes.length rgb) width height
         (3 * width * height));
  write_png file ~width ~height rgb;
  Printf.printf "%s: computed in %.2fs, %s written\n%!" name seconds file;
  (* For run.sh, which compares the checksum with the one computed by Lean. *)
  Printf.printf "%s: Adler-32 of the pixels %d\n%!" name (adler32 rgb)

(* Usage: mandel.exe [DIRECTORY [WIDTH HEIGHT [SAMPLES [BANDS]]]] *)
let () =
  Lean_types.Program.start ();
  let argument n name default =
    if Array.length Sys.argv <= n
    then default
    else
      match int_of_string_opt Sys.argv.(n) with
      | Some value when value > 0 -> value
      | Some _ | None ->
        failwith
          (Printf.sprintf "%s must be a positive integer; got %S" name
             Sys.argv.(n))
  in
  let directory = if Array.length Sys.argv > 1 then Sys.argv.(1) else "." in
  let width = argument 2 "WIDTH" 1200 in
  let height = argument 3 "HEIGHT" 800 in
  let samples = argument 4 "SAMPLES" 2 in
  let bands = argument 5 "BANDS" 32 in
  let nat = Lean_types.Nat.of_int in
  let view compute max_iter () =
    compute (nat width) (nat height) (nat max_iter) (nat samples) (nat bands)
  in
  render "whole set"
    (Filename.concat directory "mandel.png")
    ~width ~height
    (view Mandel.mandel_render 2000);
  render "zoom"
    (Filename.concat directory "mandel_zoom.png")
    ~width ~height
    (view Mandel.mandel_render_zoom 20000)
