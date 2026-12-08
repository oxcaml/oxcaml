(* The unit defines its own [Foo] -- a generative functor, unlike the plain
   module [Lib__bar] that [-bind Foo Lib__bar] makes [Foo] stand for. The
   unit's [Foo] shadows it: [Foo ()] below instantiates the functor. *)
module Foo () = struct
  let here = ()
end

module Inst = Foo ()

let _ = Inst.here
