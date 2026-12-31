(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

let prime = 0x100000001B3L

let cond_update b m =
  let h = ref 0L in
  for j = 0 to m - 1 do
    let c = Char.code (Bytes.unsafe_get b j) in
    if c <> 0 then h := Int64.mul (Int64.logxor !h (Int64.of_int c)) prime
  done;
  !h

let two_exits b m =
  let h = ref 0L in
  let ok = ref true and j = ref 0 in
  while !ok && !j < m do
    let c = Char.code (Bytes.unsafe_get b !j) in
    ok := c <> 0;
    h := Int64.mul (Int64.logxor !h (Int64.of_int c)) prime;
    incr j
  done;
  !h

let while_cond_only_break b m =
  let h = ref 0L in
  let j = ref 0 in
  while !j < m do
    let c = Char.code (Bytes.unsafe_get b !j) in
    if c = 0
    then j := m
    else h := Int64.mul (Int64.logxor !h (Int64.of_int c)) prime;
    incr j
  done;
  !h
