let f () = [%probe "defined" ()]

let defined () = [%probe_is_enabled "defined"]

let undefined () = [%probe_is_enabled "undefined"]
