let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let copy_value sink decoded =
  if not (Uchar.utf_decode_is_valid decoded) then invalid_arg "source encoding";
  let value = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
  Sink.append sink value

let copy_source source =
  let sink = Sink.create (String.length source) in
  let rec loop offset =
    if offset < String.length source then begin
      let decoded = String.get_utf_8_uchar source offset in
      copy_value sink decoded;
      loop (offset + Uchar.utf_decode_length decoded)
    end
  in
  Fun.protect
    ~finally:(fun () -> Sink.output stdout sink)
    (fun () -> loop 0)

let () =
  if Array.length Sys.argv <> 2 then invalid_arg "copy";
  copy_source (read_file Sys.argv.(1))
