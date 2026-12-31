include File_cache.Make (struct
    let cache_name = "Directory_content_cache"
    type t = string array

    (* For backwards compatibility, simulate the behavior of [Misc.find_in_path] by
       silently ignoring directories that don't exist and treating [""] as the current
       directory. *)
    let read dir =
      Merlin_workspace.Io.dir_entries
        (if dir = "" then Filename.current_dir_name else dir)
      |> Array.of_list

    let cache_kind : File_id.kind = Directory
  end)
