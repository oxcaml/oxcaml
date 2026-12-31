(* The OxCaml build links private copies of yojson, sedlex, menhirLib and
   cmdliner into oxcaml-private/, each referred to as [oxcaml_private_<name>]
   (see ../HACKING.jst.md). They also take Ocaml_common from ppxlib's
   ppxlib_ast.private.compiler_libs. Neither exists outside of that build, so
   this rewrites the dune files under compiler/ to use the regular packages instead. *)

#directory "+str"
#load "str.cma"

let rewrites =
  List.map
    (fun (re, by) -> Str.regexp re, by)
    [ "[ \t\r\n]*-open[ \t\r\n]+Oxcaml_private_[a-z_]+", ""
    ; "\\bppxlib_ast\\.private\\.compiler_libs\\b", "ocaml-compiler-libs.common"
    ; "\\boxcaml_private_sedlex_ppx\\b", "sedlex.ppx"
    ; "\\boxcaml_private_menhirlib\\b", "menhirLib"
    ; "\\boxcaml_private_\\(cmdliner\\|sedlex\\|yojson\\)\\b", "\\1"
    ]

let rec dune_files dir =
  Sys.readdir dir
  |> Array.to_list
  |> List.concat_map (fun name ->
    let path = Filename.concat dir name in
    if Sys.is_directory path
    then dune_files path
    else if String.equal name "dune"
    then [ path ]
    else [])

let () =
  List.iter
    (fun path ->
      let contents = In_channel.with_open_bin path In_channel.input_all in
      let rewritten =
        List.fold_left
          (fun s (re, by) -> Str.global_replace re by s)
          contents
          rewrites
      in
      if not (String.equal contents rewritten)
      then
        Out_channel.with_open_bin path (fun oc ->
          Out_channel.output_string oc rewritten))
    (dune_files "./compiler")
