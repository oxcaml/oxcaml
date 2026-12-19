let count p (a : int array) =
  let n = ref 0 in
  for i = 0 to Array.length a - 1 do
    if p a.(i) then incr n
  done;
  !n
