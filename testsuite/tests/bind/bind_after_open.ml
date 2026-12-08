(* Compiled with [-open Wrap -bind Foo Lib__bar]: the [Foo] given by [-bind]
   shadows the [Foo] opened before it, so [Foo.x] is [Lib__bar.x]. *)
let y = Foo.x
