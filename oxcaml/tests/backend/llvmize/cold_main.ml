let () =
  let s = Marshal.to_string Cold.cold [Marshal.Closures] in
  let f : int -> int = Marshal.from_string s 0 in
  Printf.printf "%d\n" (f 41)
