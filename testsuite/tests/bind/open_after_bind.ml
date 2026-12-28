(* Compiled with [-bind Foo Lib__bar -open Wrap]: the [Foo] opened after the
   one given by [-bind] shadows it. *)
let y = Foo.only_wrap
