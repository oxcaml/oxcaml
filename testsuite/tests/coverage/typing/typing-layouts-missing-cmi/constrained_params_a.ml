type ('a : any) foo = Foo of 'a

(* A constructor and a record field whose layout is not known: their
   representations are computed from the arguments of the type. *)
type ('a, 'b : any) v : value = A of 'b | B constraint 'a = 'b foo
type ('a, 'b : any) r : value = { x : 'b } constraint 'a = 'b foo
