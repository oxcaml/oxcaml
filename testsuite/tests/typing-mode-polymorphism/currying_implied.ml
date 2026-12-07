(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let const2 x y = 0
[%%expect.type {|
val const2 : 'a @ [< global] -> 'b @ 'm -> int @ 'n
|}]

let fst2 x y = x
[%%expect.type {|
val fst2 : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm]
|}]

let three x y z = (x, z)
[%%expect.type {|
val three :
  'a @ [< 'm & global] ->
  'b @ [< global] -> 'c @ [< 'n & global] -> 'a * 'c @ [> 'n | 'm]
|}]

let pair x y = (x, y)
[%%expect.type {|
val pair :
  'a @ [< 'm & global] -> 'b @ [< 'n & global] -> 'a * 'b @ [> 'n | 'm]
|}]

let apply f x = f x
[%%expect.type {|
val apply :
  ('a @ [> 'm] -> 'b @ [< 'n & global]) @ [< global] ->
  'a @ [< 'm] -> 'b @ [> 'n | dynamic]
|}]

let compose f g x = f (g x)
[%%expect.type {|
val compose :
  ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
  ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
  'c @ [< 'o] -> 'b @ [> 'n | dynamic]
|}]

let flip f x y = f y x
[%%expect.type {|
val flip :
  ('a @ [> 'm] -> 'b @ [> 'n] -> 'c @ [< 'o & global]) @ [< global] ->
  'b @ [< 'n & global] -> 'a @ [< 'm] -> 'c @ [> 'o | dynamic]
|}]

let add a b = a + b
[%%expect.principal {|
val add : int @ [< global] -> int @ 'm -> int @ [> dynamic]
|}]
[%%expect.type {|
val add : int @ 'm -> int @ 'n -> int @ [> dynamic]
|}]

let once_closure (x @ once) = fun y -> (x, y)
[%%expect.type {|
val once_closure :
  'a @ [< 'm & global > once] ->
  'b @ [< 'n & global] -> 'a * 'b @ [> 'n | 'm | once]
|}]

let portable_closure (x @ portable contended) y = (x, y)
[%%expect.type {|
val portable_closure :
  'a @ [< 'm & global portable > contended] ->
  'b @ [< 'n & global] -> 'a * 'b @ [> 'n | 'm | contended]
|}]

type ('a, 'b) pair_record = { a : 'a; b : 'b }
[%%expect.type {|
type ('a, 'b) pair_record = { a : 'a; b : 'b; }
|}]

let mk_record a b = { a; b }
[%%expect.type {|
val mk_record :
  'a @ [< 'm & global] ->
  'b @ [< 'n & global] -> ('a, 'b) pair_record @ [> 'n | 'm]
|}]

let local_closure x = exclave_ (fun y -> (x, y))
[%%expect.type {|
val local_closure :
  'a @ [< 'm & global] ->
  ('b @ [< 'n & global] -> 'a * 'b @ [> 'n | 'm]) @ [> close('m) | local]
|}]

let use_and_return g x = ignore (g x); g
[%%expect.principal {|
val use_and_return :
  ('a @ ([> 'm] as 'n) ->
   'b @ ([< global many uncontended forkable unyielding read_write] as 'o)) @ [< 'p & global many] ->
  'a @ [< 'm] -> ('a @ 'n -> 'b @ 'o) @ [> 'p | aliased]
|}]
[%%expect.type {|
val use_and_return :
  ('a @ ([> 'm] as 'n) ->
   'b @ ([< global many uncontended forkable unyielding read_write] as 'o)) @ [< 'p mod aliased contended immutable & global many] ->
  'a @ [< 'm] -> ('a @ 'n -> 'b @ 'o) @ [> 'p | aliased]
|}]

let both_branches g x = if x then g else (fun y -> y)
[%%expect.type {|
val both_branches :
  ('a @ ([< 'm] as 'n) -> 'a @ ([> 'm] as 'o)) @ [< 'p & global] ->
  bool @ 'q -> ('a @ 'n -> 'a @ 'o) @ [> 'p | dynamic]
|}]

type 'a cell = { mutable v : 'a }
[%%expect.type {|
type 'a cell = { mutable v : 'a; }
|}]

let store_and_call c g x = c.v <- g; c.v x
[%%expect.type {|
val store_and_call :
  ('a @ ([> 'm] as 'n) -> 'b @ ([< 'o & global] as 'p)) cell @ [< global uncontended read_write] ->
  ('a @ 'n -> 'b @ 'p) @ [< global many uncontended forkable unyielding read_write] ->
  'a @ [< 'm] -> 'b @ [> 'o | dynamic]
|}]

let unique_fst (x @ unique) y = x
[%%expect.type {|
val unique_fst : 'a @ [< 'm & global unique] -> 'b @ 'n -> 'a @ [> 'm]
|}]

let unique_closure (x @ unique) = fun y -> x
[%%expect.type {|
val unique_closure : 'a @ [< 'm & global unique] -> 'b @ 'n -> 'a @ [> 'm]
|}]

let unique_cell (c @ unique) x = c.v <- x; c
[%%expect.principal {|
val unique_cell :
  'a cell @ [< 'm & global unique corrupted write] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  'a cell @ [> 'm]
|}]
[%%expect.type {|
val unique_cell :
  'a cell @ [< 'm & global unique corrupted write] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  'a cell @ [> 'm mod many forkable unyielding]
|}]

let stack_args g = g (stack_ (1, 2)) (stack_ (3, 4)); ()
[%%expect.type {|
val stack_args :
  (int * int @ [> local] -> int * int @ [> local] -> 'a @ 'm) @ 'n ->
  unit @ 'o
|}]

let aliased_return (o : < m : 't > as 'o) : 't = fun a b -> ignore (a, b); o
[%%expect.principal {|
val aliased_return :
  < m : 'b @ [< global many uncontended forkable unyielding read_write] ->
        'c @ [< global many uncontended forkable unyielding read_write] ->
        < m : 'a > @ [> 'm mod global many forkable unyielding] as 'a > @ [< 'm mod aliased] ->
  'a @ [> close('m) mod many | stateful]
|}]
[%%expect.type {|
val aliased_return :
  (< m : 'c @ [< global many uncontended forkable unyielding read_write] ->
         'd @ [< global many uncontended forkable unyielding read_write] ->
         'a @ [> 'm mod global many forkable unyielding] as 'b >
   as 'a) @ [< 'm mod aliased] ->
  'b @ [> close('m) mod many | stateful]
|}]

module M : sig
  val f : (< m : 'c -> 'd -> 'a > as 'a) @ contended -> 'c -> 'd -> 'a
end = struct
  let f = aliased_return
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f = aliased_return
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f :
             (< m : 'c @ [< global many uncontended forkable unyielding read_write] ->
                    'd @ [< global many uncontended forkable unyielding read_write] ->
                    'a @ [> 'm mod global many forkable unyielding] as 'b >
              as 'a) @ [< 'm mod aliased] ->
             'b @ [> close('m) mod many | stateful]
         end
       is not included in
         sig
           val f :
             (< m : 'c -> 'd -> 'a > as 'a) @ contended -> 'c -> 'd -> 'a
         end
       Values do not match:
         val f :
           (< m : 'c @ [< global many uncontended forkable unyielding read_write] ->
                  'd @ [< global many uncontended forkable unyielding read_write] ->
                  'a @ [> 'm mod global many forkable unyielding] as 'b >
            as 'a) @ [< 'm mod aliased] ->
           'b @ [> close('m) mod many | stateful]
       is not included in
         val f : (< m : 'c -> 'd -> 'a > as 'a) @ contended -> 'c -> 'd -> 'a
       The type
         "(< m : 'c @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
                ('d @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
                 'a @ [< global uncontended read_write > 'm mod global many forkable unyielding | nonportable stateful dynamic]) @ [< global many forkable unyielding > nonportable stateful dynamic]
                as 'b >
          as 'a) @ [< 'm mod aliased & uncontended read_write] ->
         'b @ [> close('m) mod many | nonportable stateful]"
       is not compatible with the type
         "(< m : 'c -> 'd -> 'e > as 'e) @ contended -> 'c -> 'd -> 'e"
       The argument mode was expected to be "uncontended" but is "contended"
|}]
[%%expect.principal {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f = aliased_return
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f :
             < m : 'b @ [< global many uncontended forkable unyielding read_write] ->
                   'c @ [< global many uncontended forkable unyielding read_write] ->
                   < m : 'a > @ [> 'm mod global many forkable unyielding]
                   as 'a > @ [< 'm mod aliased] ->
             'a @ [> close('m) mod many | stateful]
         end
       is not included in
         sig
           val f :
             (< m : 'c -> 'd -> 'a > as 'a) @ contended ->
             'c -> 'd -> (< m : 'c -> 'd -> 'b > as 'b)
         end
       Values do not match:
         val f :
           < m : 'b @ [< global many uncontended forkable unyielding read_write] ->
                 'c @ [< global many uncontended forkable unyielding read_write] ->
                 < m : 'a > @ [> 'm mod global many forkable unyielding]
                 as 'a > @ [< 'm mod aliased] ->
           'a @ [> close('m) mod many | stateful]
       is not included in
         val f :
           (< m : 'c -> 'd -> 'a > as 'a) @ contended ->
           'c -> 'd -> (< m : 'c -> 'd -> 'b > as 'b)
       The type
         "< m : 'b @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
               ('c @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
                < m : 'a > @ [< global uncontended read_write > 'm mod global many forkable unyielding | nonportable stateful dynamic]) @ [< global many forkable unyielding > nonportable stateful dynamic]
               as 'a > @ [< 'm mod aliased & uncontended read_write] ->
         'a @ [> close('m) mod many | nonportable stateful]"
       is not compatible with the type
         "(< m : 'b -> 'c -> 'd > as 'd) @ contended ->
         'b -> 'c -> (< m : 'b -> 'c -> 'e > as 'e)"
       The argument mode was expected to be "uncontended" but is "contended"
|}]
