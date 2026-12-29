(* Minimisation of failing inputs, by removing chunks of decreasing size while
   the failure persists (a variant of delta debugging), within a budget of
   tests. *)

let remove a i len =
  Array.append (Array.sub a 0 i)
    (Array.sub a (i + len) (Array.length a - i - len))

let minimise ?(budget = 2000) ~test items =
  let calls = ref 0 in
  let test a =
    incr calls;
    !calls <= budget && test a
  in
  let rec pass a chunk =
    let a' =
      let rec go a i =
        if i >= Array.length a
        then a
        else
          let len = min chunk (Array.length a - i) in
          let candidate = remove a i len in
          if Array.length candidate > 0 && test candidate
          then go candidate i
          else go a (i + chunk)
      in
      go a 0
    in
    if !calls > budget
    then a'
    else if chunk > 1
    then pass a' (chunk / 2)
    else if Array.length a' < Array.length a
    then pass a' 1
    else a'
  in
  let n = Array.length items in
  if n <= 1
  then items
  else
    let a = pass items (max 1 (n / 2)) in
    a

(* Replace elements by simpler ones, one at a time, when the failure
   persists. *)
let simplify ?(budget = 500) ~simpler ~test items =
  let calls = ref 0 in
  let a = Array.copy items in
  Array.iteri
    (fun i x ->
      List.iter
        (fun y ->
          if !calls < budget && y <> a.(i)
          then begin
            let old = a.(i) in
            a.(i) <- y;
            incr calls;
            if not (test a) then a.(i) <- old
          end)
        (simpler x))
    items;
  a
