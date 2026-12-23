(* The parsing of perf script output by oxcaml-fdo-decode ([Perf_script]). *)

module Perf_script = Fdo_decode.Perf_script

(* A position-independent executable, whose code is at file offsets 0x1000 to
   0x2000, linked at 0x401000. *)
let executable : Perf_script.Executable.t =
  { path = "/bin/app.exe";
    address_of_offset =
      (fun offset ->
        if Int64.compare offset 0x1000L >= 0 && Int64.compare offset 0x2000L < 0
        then Some (Int64.add 0x400000L offset)
        else None)
  }

let samples text =
  let file = Filename.temp_file "perf_script_parsing" ".txt" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      Out_channel.with_open_text file (fun oc ->
          Out_channel.output_string oc text);
      In_channel.with_open_text file (fun ic ->
          let samples = ref [] in
          Perf_script.iter_channel ~executable ic ~f:(fun sample ->
              samples := sample :: !samples);
          List.rev !samples))

let print_sample ({ count; branches } : Perf_script.Sample.t) =
  let address a =
    if Int64.equal a Perf_script.foreign
    then "foreign"
    else Printf.sprintf "%Lx" a
  in
  Printf.printf "  %Ld:%s\n" count
    (String.concat ""
       (List.map
          (fun ({ source; target } : Perf_script.Branch.t) ->
            Printf.sprintf " %s->%s" (address source) (address target))
          branches))

let test name lines =
  Printf.printf "%s:\n" name;
  match samples (String.concat "\n" lines) with
  | samples -> List.iter print_sample samples
  | exception Perf_script.Malformed message ->
    Printf.printf "  error: %s\n" message

let mmap pid start =
  Printf.sprintf
    "%d PERF_RECORD_MMAP2 %d/%d: [0x%x(0x1000) @ 0x1000 fd:01 1 2]: r-xp \
     /bin/app.exe"
    pid pid pid start

let () =
  test "samples"
    [ mmap 10 0x55550000;
      "10 2 0x55550010/0x55550004/P/-/-/0/COND/- \
       0x7f0000000000/0x55550010/P/-/-/0";
      "    10          7 ";
      "10 3 0x55550020/0x55550030/P/-/-/0" ];
  test "garbage sample" ["not a sample"];
  test "garbage branch" [mmap 10 0x55550000; "10 1 x/y/z"];
  test "sample without a period" [mmap 10 0x55550000; "10"]

(* Mappings in several processes, with a fork, an exec and foreign code. *)
let () =
  test "translation"
    [ "10 PERF_RECORD_COMM exec: app.exe:10/10";
      mmap 10 0x55550000;
      "10 2 0x55550010/0x55550004/P/-/-/0";
      "10 PERF_RECORD_FORK(11:11):(10:10)";
      "11 3 0x55550010/0x55550004/P/-/-/0";
      "12 PERF_RECORD_COMM exec: app.exe:12/12";
      mmap 12 0x66660000;
      "12 5 0x66660010/0x66660004/P/-/-/0";
      "12 7 0x66660010/0x7f000004/P/-/-/0" ];
  test "no mapping of the executable" ["10 1 0x55550010/0x55550004/P/-/-/0"]
