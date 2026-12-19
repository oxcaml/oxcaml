(* The arguments of a self tail call can be in registers of different types than
   the parameters at the same locations: here, [y] is passed as an [Int] but
   received as a [Val]. *)

external to_float : float# -> float = "%box_float"

external of_float : float -> float# = "%unbox_float"

type xy = #{ x : float; y : int }

type wxyz = #{ w : float#; xy : xy; z : int }

let[@loop] rec fib n (#{ w; xy = #{ x; y }; z } as p) =
  let w = to_float w in
  if Float.compare w (Float.of_int n) > 0
  then p
  else
    fib n #{ w = of_float (w +. x); xy = #{ x = w; y = Float.to_int x }; z = y }

let () =
  let #{ w; xy = #{ x; y }; z } =
    fib 4 #{ w = #1.0; xy = #{ x = 0.0; y = 0 }; z = 0 }
  in
  Printf.printf "%.1f %.1f %d %d\n" (to_float w) x y z
