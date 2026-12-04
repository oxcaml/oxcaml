(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                  James Rayman, Jane Street, New York                   *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* See expectcommon.mli for usage *)

module Toplevel = struct
  let override_sys_argv = Opttoploop.override_sys_argv
  let initialize_toplevel_env = Opttoploop.initialize_toplevel_env
  let load_file = Opttoploop.load_file
  let execute_phrase = Opttoploop.execute_phrase
  let with_async_exns = Sys.with_async_exns
end

let read_anonymous_arg =
  Expectcommon.read_anonymous_arg ~object_extensions:[".cmxs"; ".cmx"; ".cmxa"]

module Options = struct
  include Oxcaml_args.Make_opttop_options (struct
    include Oxcaml_args.Default.Opttopmain
    let _stdin () = (* disabled *) ()
    let _args = Arg.read_arg
    let _args0 = Arg.read_arg0
    let anonymous s = read_anonymous_arg s
  end)

  (* Unlike the interactive toplevel, [expectnat] does not record debugging
     information by default. *)
  let list =
    ("-g", Arg.Set Clflags.debug, " Record debugging information") :: list
end;;

let () =
  Expectcommon.register_assembly_callback :=
    Some Emit.register_expect_asm_callback;
  Expectcommon.set_assembly_whole_function :=
    Some (fun b -> Emit.expect_asm_whole_function := b);
  Expectcommon.register_compilation_unit_callback :=
    Some Flambda2.register_compilation_unit_callback;
  Expectcommon.run
    ~read_anonymous_arg
    ~extra_args:Options.list
    ~extra_init:(fun () ->
      Clflags.set_target Clflags.Target.Native;
      Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
      (* Phrases are compiled into expectnat's own image, so the variant
         flag defaults must describe the variant this binary was actually
         built for rather than the installation default from [Config] (the
         two differ in a copy built in a codegen-variant context).
         [extra_init] runs before [Arg.parse], so explicit
         variant-selecting flags still override; a remaining mismatch is
         rejected by the admission check on the phrase load path in
         [Opttoploop].  This also makes the implicit standard library root
         (when no -nostdlib/-I is given) resolve against the host variant's
         library tree. *)
      Codegen_variant.apply Opttoploop.host_variant)
    (module Toplevel)
