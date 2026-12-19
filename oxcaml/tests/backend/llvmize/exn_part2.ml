open Exn_part1

exception Exn3

let[@inline never] [@local never] catch_exn1_from_llvm () =
  let r = ref1 in
  try
    r := 2;
    raise_exn1_catch_exn2_from_ocaml ()
  with Exn1 n ->
    my_print_int !r;
    my_print_int n [@nontail]

let[@inline never] [@local never] raise_exn1_catch_exn2_from_llvm () =
  let r = ref1 in
  r := 3;
  try raise_exn1_from_ocaml 30 with Exn2 -> ()

let[@inline never] [@local never] catch_exn1_nested_from_llvm () =
  let r = ref1 in
  try
    r := 4;
    raise_exn1_catch_exn2_from_llvm ()
  with Exn1 n ->
    my_print_int !r;
    my_print_int n [@nontail]

let[@inline never] [@local never] raise_1 n () : unit =
  raise_exn1_from_ocaml n [@nontail]

let[@inline never] [@local never] raise_2 () : unit = raise Exn2

let[@inline never] [@local never] raise_3 () : unit = raise Exn3

let[@inline never] [@local never] complicated do_raise =
  let outer = secret 20 in
  try
    let x = secret 30 in
    try
      let y = secret 40 in
      try
        do_raise ();
        123123
      with Exn2 -> x + y
    with Exn1 n -> n + x
  with Exn3 -> outer

let[@inline never] [@local never] raise_in_loop () =
  for i = 0 to 1000 do
    try raise_exn1_from_ocaml i with Exn1 n -> assert (n = i)
  done

let[@inline never] [@local never] catch_wildcard () =
  try raise_3 () with _ -> print_endline "caught"

module Exn_gc = struct
  (* Exceptions interacting with the GC, mutable variables and the stack. *)

  exception Found of int

  let[@inline never] [@local never] raise_after ~(gc : unit -> unit) n =
    gc ();
    raise (Found n)

  (* Values live in the handler are moved by collections in the try body. *)
  let[@inline never] [@local never] live_in_handler ~gc n =
    let ints = List.init n (fun i -> i) in
    let str = String.make n 'x' in
    try raise_after ~gc (List.length ints)
    with Found m -> m + List.fold_left ( + ) 0 ints + String.length str

  (* Mutable variables updated in the try body are read in the handler. *)
  let[@inline never] [@local never] mutable_in_handler ~gc n =
    let sum = ref 0 in
    let last = ref [] in
    try
      for i = 0 to n do
        sum := !sum + i;
        last := [i];
        if i = n then raise_after ~gc i
      done;
      -1
    with Found _ -> !sum + List.hd !last

  (* Raises without backtraces, both local and from a callee. *)
  let[@inline never] [@local never] raise_notrace_from_callee n =
    raise_notrace (Found n)

  let[@inline never] [@local never] notrace n =
    let local = try if n > 0 then raise_notrace Exit else 0 with Exit -> 1 in
    let remote = try raise_notrace_from_callee n with Found m -> m in
    local + remote

  (* Exceptions raised by C functions. *)
  let[@inline never] [@local never] from_c s =
    try int_of_string s with Failure _ -> String.length s

  (* Handlers re-raise to outer handlers, allocating on the way. *)
  let[@inline never] [@local never] nested ~gc n =
    try
      try try raise_after ~gc n with Found m -> raise (Found (m + 1))
      with Found m ->
        let l = List.init m (fun i -> i) in
        gc ();
        raise (Found (List.length l + 1))
    with Found m -> m

  (* Many traps pushed and popped in a loop. *)
  let[@inline never] [@local never] loop ~gc n =
    let caught = ref 0 in
    for i = 1 to n do
      try if i mod 3 = 0 then raise_after ~gc i
      with Found m -> caught := !caught + m
    done;
    !caught
end

module Raise_young = struct
  (* A raise passes the current allocation pointer to the handler, so blocks
     allocated before the raise, like the exception, survive the handler's
     allocations. *)

  exception E of int ref

  let[@inline never] raise_fresh x = raise_notrace (E (ref x))

  let[@inline never] catch_local x =
    match
      if Sys.opaque_identity true then raise_notrace (E (ref x)) else ref 0
    with
    | r -> !r
    | exception E r ->
      let a = Sys.opaque_identity (ref 100) in
      !r + !a
end

module Raise_ds = struct
  (* Raises go to native handlers, which expect the domain state in R14. The
     exception has many fields, computed from values that are live together, so
     that LLVM uses R14 for something else before the raise. *)

  exception
    E of
      (int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int
      * int)

  let[@inline never] g (a : int) = Sys.opaque_identity a

  let[@inline never] f n =
    let a = Sys.opaque_identity (Array.init 16 (fun i -> g i)) in
    let v0 = Sys.opaque_identity (Array.unsafe_get a 0 + n) in
    let v1 = Sys.opaque_identity (Array.unsafe_get a 1 + n) in
    let v2 = Sys.opaque_identity (Array.unsafe_get a 2 + n) in
    let v3 = Sys.opaque_identity (Array.unsafe_get a 3 + n) in
    let v4 = Sys.opaque_identity (Array.unsafe_get a 4 + n) in
    let v5 = Sys.opaque_identity (Array.unsafe_get a 5 + n) in
    let v6 = Sys.opaque_identity (Array.unsafe_get a 6 + n) in
    let v7 = Sys.opaque_identity (Array.unsafe_get a 7 + n) in
    let v8 = Sys.opaque_identity (Array.unsafe_get a 8 + n) in
    let v9 = Sys.opaque_identity (Array.unsafe_get a 9 + n) in
    let v10 = Sys.opaque_identity (Array.unsafe_get a 10 + n) in
    let v11 = Sys.opaque_identity (Array.unsafe_get a 11 + n) in
    let v12 = Sys.opaque_identity (Array.unsafe_get a 12 + n) in
    let v13 = Sys.opaque_identity (Array.unsafe_get a 13 + n) in
    let v14 = Sys.opaque_identity (Array.unsafe_get a 14 + n) in
    let v15 = Sys.opaque_identity (Array.unsafe_get a 15 + n) in
    if Sys.opaque_identity true
    then
      raise_notrace
        (E
           ( v0 * v1,
             v1 * v2,
             v2 * v3,
             v3 * v4,
             v4 * v5,
             v5 * v6,
             v6 * v7,
             v7 * v8,
             v8 * v9,
             v9 * v10,
             v10 * v11,
             v11 * v12,
             v12 * v13,
             v13 * v14,
             v14 * v15,
             v15 * v0 ))
    else n

  let sum (x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15)
      =
    x0 + x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13
    + x14 + x15
end
