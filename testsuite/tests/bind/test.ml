(* TEST
(* Tests the -bind and -open-global flags.

   [-bind <name> <module>] lets the source of the compiled unit refer to the
   compilation unit [<module>], typically a hidden dependency, as [<name>].
   The unit's .cmi is unaffected: it mentions the module under its real name.
   Under [-short-paths], which every compilation below uses, printed types may
   use [<name>] in place of the unit's own name.

   [-open-global <module>] opens the compilation unit [<module>], which stays
   hidden if it is a hidden dependency.

   Module [Lib__bar] (in subdirectory [lib]) is a hidden dependency, via
   [-H lib]; the source refers to a module [Foo] that only exists via
   [-bind Foo Lib__bar]. *)

 subdirectories = "lib";
 readonly_files =
   "use_foo.ml consumer.ml withmli.mli withmli.ml consumer_mli.ml \
    collide.ml collide_consumer.ml dup_bind.ml open_foo.ml \
    mention_only.ml mention_only_consumer.ml misspelt.ml old_name.ml \
    hide.ml wrap.ml bind_after_open.ml \
    open_after_bind.ml vis.ml cmimod.mli order_open.ml order_open_cmi.ml \
    order_open_global.ml order_bind.ml";
 ocamlc_flags = "-short-paths";

 setup-ocamlc.byte-build-env;
 flags = "-nostdlib -nopervasives -I lib";
 module = "lib/lib__bar.ml";
 ocamlc.byte;

 (* [-bind Foo Lib__bar] lets [use_foo.ml] refer to [Foo]. *)
 flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
 module = "use_foo.ml";
 ocamlc.byte;

 (* A consumer compiled WITHOUT -bind sees [Use_foo.y : Lib__bar.t]. *)
 flags = "-nostdlib -nopervasives -I lib";
 module = "consumer.ml";
 ocamlc.byte;

 {
   (* [-i] under [-bind] prints [val y : Foo.t], which is valid under the
      same flags, rather than [val y : Lib__bar.t]. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar -i";
   module = "use_foo.ml";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/bind_i.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* Without -bind, [Foo] is unbound. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference =
     "${test_source_directory}/unbound_foo.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* The module stays hidden under its own name. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
   module = "old_name.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/old_name.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* ... unless it is bound to its own name. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Lib__bar Lib__bar";
   module = "old_name.ml";
   ocamlc.byte;
   (* [-i] then prints a single [Lib__bar]. *)
   flags = "-nostdlib -nopervasives -H lib -bind Lib__bar Lib__bar -i";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/own_name.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* The module may also be visible, in which case it stays visible under
      its own name. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -I lib -bind Foo Lib__bar";
   module = "use_foo.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -I lib -open-global Lib__bar";
   module = "hide.ml";
   ocamlc.byte;
 }{
   (* Separate .mli and .ml, both compiled with -bind: the name resolves on
      both sides, and the implementation matches the interface. A consumer
      then uses [Withmli.w] without any flag. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
   module = "withmli.mli";
   ocamlc.byte;
   module = "withmli.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -I lib";
   module = "consumer_mli.ml";
   ocamlc.byte;
 }{
   (* The unit defines its own [Foo], which shadows [-bind Foo Lib__bar]. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
   module = "collide.ml";
   ocamlc.byte;
   (* A consumer (no -bind) sees [Collide.Foo] as the unit's own generative
      functor. *)
   flags = "-nostdlib -nopervasives -I lib";
   module = "collide_consumer.ml";
   ocamlc.byte;
 }{
   (* Repeated [-bind] under the same name: the last one wins, so [Foo]
      resolves to [Lib__baz] and [Foo.only_baz] (present only in [Lib__baz])
      type-checks. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   module = "lib/lib__baz.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar \
            -bind Foo Lib__baz";
   module = "dup_bind.ml";
   ocamlc.byte;
 }{
   (* [-bind] and [-open] are processed in command-line order: an [-open]
      can refer to a name bound before it... *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar -open Foo";
   module = "open_foo.ml";
   ocamlc.byte;
 }{
   (* ... but not to one bound after it. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -open Foo -bind Foo Lib__bar";
   module = "open_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference =
     "${test_source_directory}/open_before_bind.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* [-open], [-open-cmi], [-open-global] and [-bind] are processed in
      command-line order: each one brings a module [M] into scope, and the
      last one shadows the others, whichever it is. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__hid.ml";
   ocamlc.byte;
   module = "lib/lib__bnd.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives";
   module = "vis.ml";
   ocamlc.byte;
   module = "cmimod.mli";
   ocamlc.byte;
   {
     flags = "-nostdlib -nopervasives -H lib -bind M Lib__bnd \
              -open-global Lib__hid -open-cmi cmimod.cmi -open Vis";
     module = "order_open.ml";
     ocamlc.byte;
   }{
     flags = "-nostdlib -nopervasives -H lib -open Vis -bind M Lib__bnd \
              -open-global Lib__hid -open-cmi cmimod.cmi";
     module = "order_open_cmi.ml";
     ocamlc.byte;
   }{
     flags = "-nostdlib -nopervasives -H lib -open-cmi cmimod.cmi -open Vis \
              -bind M Lib__bnd -open-global Lib__hid";
     module = "order_open_global.ml";
     ocamlc.byte;
   }{
     flags = "-nostdlib -nopervasives -H lib -open-global Lib__hid \
              -open-cmi cmimod.cmi -open Vis -bind M Lib__bnd";
     module = "order_bind.ml";
     ocamlc.byte;
   }
 }{
   (* A bound name shadows a module of the same name opened before it, and
      is shadowed by one opened after it. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives";
   module = "wrap.ml";
   ocamlc.byte;
   {
     flags = "-nostdlib -nopervasives -H lib -open Wrap -bind Foo Lib__bar";
     module = "bind_after_open.ml";
     ocamlc.byte;
   }{
     flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar -open Wrap";
     module = "open_after_bind.ml";
     ocamlc.byte;
   }
 }{
   (* [Foo] is only mentioned, under [-no-alias-deps]: a consumer still
      resolves the module. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -no-alias-deps -bind Foo Lib__bar";
   module = "mention_only.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -I lib";
   module = "mention_only_consumer.ml";
   ocamlc.byte;
 }{
   (* Bound names are offered as spelling suggestions. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
   module = "misspelt.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/misspelt.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* [-open-global Lib__bar]: the contents of [Lib__bar] are in scope, but
      [Lib__bar] itself stays hidden. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -open-global Lib__bar";
   module = "hide.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "${test_source_directory}/hide.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* [-open-global] of a unit that does not exist is reported like [-open]. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -H lib -open-global Missing";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference =
     "${test_source_directory}/open_global_missing.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* A name bound to a unit that does not exist is reported when used. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Missing";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference =
     "${test_source_directory}/bind_missing.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* A name must be bound to a compilation unit, not to a path. *)
   setup-ocamlc.byte-build-env;
   compiler_output = "bind.raw";
   flags = "-nostdlib -nopervasives -H lib -bind Foo Outer.Lib__bar";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   script = "sh ${test_source_directory}/strip_program_name.sh bind.raw";
   output = "compiler-output";
   script;
   compiler_output = "compiler-output";
   compiler_reference =
     "${test_source_directory}/bind_not_unit.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* Likewise for [-open-global]. *)
   setup-ocamlc.byte-build-env;
   compiler_output = "open-global.raw";
   flags = "-nostdlib -nopervasives -H lib -open-global Outer.Lib__bar";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   script = "sh ${test_source_directory}/strip_program_name.sh open-global.raw";
   output = "compiler-output";
   script;
   compiler_output = "compiler-output";
   compiler_reference =
     "${test_source_directory}/open_global_not_unit.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* The bound name must be a module name... *)
   setup-ocamlc.byte-build-env;
   compiler_output = "lowercase.raw";
   flags = "-nostdlib -nopervasives -H lib -bind foo Lib__bar";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   script = "sh ${test_source_directory}/strip_program_name.sh lowercase.raw";
   output = "compiler-output";
   script;
   compiler_output = "compiler-output";
   compiler_reference =
     "${test_source_directory}/bind_lowercase_name.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* ... and not a path. *)
   setup-ocamlc.byte-build-env;
   compiler_output = "path.raw";
   flags = "-nostdlib -nopervasives -H lib -bind Outer.Foo Lib__bar";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   script = "sh ${test_source_directory}/strip_program_name.sh path.raw";
   output = "compiler-output";
   script;
   compiler_output = "compiler-output";
   compiler_reference =
     "${test_source_directory}/bind_path_name.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* Nor can it be bound to a name that is not a compilation unit. *)
   setup-ocamlc.byte-build-env;
   compiler_output = "unit.raw";
   flags = "-nostdlib -nopervasives -H lib -bind Foo lib__bar";
   module = "use_foo.ml";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   script = "sh ${test_source_directory}/strip_program_name.sh unit.raw";
   output = "compiler-output";
   script;
   compiler_output = "compiler-output";
   compiler_reference =
     "${test_source_directory}/bind_lowercase_unit.ocamlc.reference";
   check-ocamlc.byte-output;
 }{
   (* The unit being compiled can be neither used through a bound name nor
      opened, even when a .cmi for it exists. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar";
   module = "withmli.mli";
   ocamlc.byte;
   {
     flags = "-nostdlib -nopervasives -H lib -bind Foo Withmli";
     module = "withmli.ml";
     ocamlc_byte_exit_status = "2";
     ocamlc.byte;
     compiler_reference =
       "${test_source_directory}/bind_self.ocamlc.reference";
     check-ocamlc.byte-output;
   }{
     flags = "-nostdlib -nopervasives -H lib -bind Foo Lib__bar \
              -open-global Withmli";
     module = "withmli.ml";
     compiler_output = "open_global_self.output";
     ocamlc_byte_exit_status = "2";
     ocamlc.byte;
     compiler_reference =
       "${test_source_directory}/open_global_self.ocamlc.reference";
     check-ocamlc.byte-output;
   }
 }{
   (* Both flags can also be given through [OCAMLPARAM]. *)
   setup-ocamlc.byte-build-env;
   flags = "-nostdlib -nopervasives -I lib";
   module = "lib/lib__bar.ml";
   ocamlc.byte;
   set OCAMLPARAM = "bind=Foo=Lib__bar,open-global=Lib__bar,_";
   flags = "-nostdlib -nopervasives -H lib";
   module = "use_foo.ml";
   ocamlc.byte;
   module = "open_foo.ml";
   ocamlc.byte;
 }{
   (* [ocamldep] reports a use of [Foo] as a dependency on [Lib__bar], and
      [-open-global Lib__baz] as a dependency on [Lib__baz]... *)
   setup-ocamlc.byte-build-env;
   commandline = "-depend -modules -bind Foo Lib__bar -open-global Lib__baz \
                  use_foo.ml -o depend_modules.output";
   ocamlc.byte;
   output = "depend_modules.output";
   reference = "${test_source_directory}/depend_modules.reference";
   check-program-output;
 }{
   (* ... both of which it finds in the hidden directory. *)
   setup-ocamlc.byte-build-env;
   commandline = "-depend -slash -H lib -bind Foo Lib__bar \
                  -open-global Lib__baz use_foo.ml -o depend.output";
   ocamlc.byte;
   output = "depend.output";
   reference = "${test_source_directory}/depend.reference";
   check-program-output;
 }
*)
