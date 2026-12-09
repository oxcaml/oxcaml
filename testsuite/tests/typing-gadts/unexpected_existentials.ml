(* TEST
 oxpect;
*)
(** Test the error message for existential types apparearing
    in unexpected position *)
type any = Any: 'a -> any
[%%expect.type {|
type any = Any : 'a -> any
|}]

let Any x = Any ()
[%%expect.error {|
File "_", line 1, characters 4-9:
Error: Existential types are not allowed in toplevel bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

let () =
  let Any x = Any () and () = () in
  ()
[%%expect.error {|
File "_", line 1, characters 6-11:
Error: Existential types are not allowed in grouped (let ... and ...) bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


let () =
  let rec Any x = Any () in
  ()
[%%expect.error {|
File "_", line 1, characters 10-15:
Error: Existential types are not allowed in recursive bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


let () =
  let[@attribute] Any x = Any () in
  ()
[%%expect.error {|
File "_", line 1, characters 18-23:
Error: Existential types are not allowed in presence of attributes,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


class c (Any x) = object end
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Existential types are not allowed in class arguments,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

class c = object(Any x)end
[%%expect.error {|
File "_", line 1, characters 16-23:
Error: Existential types are not allowed in self patterns,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

type other = Any: _ -> other
[%%expect.type {|
type other = Any : 'a -> other
|}]

let Any x = Any ()
[%%expect.error {|
File "_", line 1, characters 4-9:
Error: Existential types are not allowed in toplevel bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


class c = let Any _x = () in object end
[%%expect.error {|
File "_", line 1, characters 14-20:
Error: Existential types are not allowed in bindings inside class definition,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

let () =
  let Any x = Any () and () = () in
  ()
[%%expect.error {|
File "_", line 1, characters 6-11:
Error: Existential types are not allowed in grouped (let ... and ...) bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


let () =
  let rec Any x = Any () in
  ()
[%%expect.error {|
File "_", line 1, characters 10-15:
Error: Existential types are not allowed in recursive bindings,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]


let () =
  let[@attribute] Any x = Any () in
  ()
[%%expect.error {|
File "_", line 1, characters 18-23:
Error: Existential types are not allowed in presence of attributes,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

class c (Any x) = object end
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: Existential types are not allowed in class arguments,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

class c = object(Any x) end
[%%expect.error {|
File "_", line 1, characters 16-23:
Error: Existential types are not allowed in self patterns,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]

class c = let Any _x = () in object end
[%%expect.error {|
File "_", line 1, characters 14-20:
Error: Existential types are not allowed in bindings inside class definition,
       but the constructor Any introduces existential types.
|}]
[%%expect.type {|
|}]
