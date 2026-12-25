(* Eta-expansion gives [create_process] and [waitpid] the unannotated types
   required by [Compiler_owee.Unix_intf.S]. *)
module Unix_for_owee = struct
  include Unix

  let create_process prog args stdin stdout stderr =
    Unix.create_process prog args stdin stdout stderr

  let waitpid flags pid = Unix.waitpid flags pid
end

let realpath path =
  try Some (Unix.realpath path) with Unix.Unix_error _ -> None

let readlink path =
  try Some (Unix.readlink path) with Unix.Unix_error _ -> None

let symlink ~target ~link =
  try Ok (Unix.symlink target link)
  with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let () =
  (match Sys.backend_type with
   | Native -> Memtrace.trace_if_requested ~context:"ocamlopt" ()
   | Bytecode | Other _ -> ());
  exit (Optmaindriver.main (module Unix_for_owee : Compiler_owee.Unix_intf.S)
    ~realpath ~readlink ~symlink
    Sys.argv Format.err_formatter
    ~flambda2:(module Flambda2))
