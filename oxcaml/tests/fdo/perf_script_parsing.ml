(* The parsing of perf script output by oxcaml-fdo-decode ([Perf_script]). *)

module Perf_script = Fdo_decode.Perf_script

let samples ?executable text =
  let file = Filename.temp_file "perf_script_parsing" ".txt" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      Out_channel.with_open_text file (fun oc ->
          Out_channel.output_string oc text);
      In_channel.with_open_text file (fun ic ->
          let samples = ref [] in
          Perf_script.iter_channel ?executable ic ~f:(fun sample ->
              samples := sample :: !samples);
          List.rev !samples))

let print_sample ({ count; branches } : Perf_script.Sample.t) =
  Printf.printf "  %Ld:%s\n" count
    (String.concat ""
       (List.map
          (fun ({ source; target } : Perf_script.Branch.t) ->
            if Int64.equal target Perf_script.foreign
            then Printf.sprintf " %Lx->foreign" source
            else Printf.sprintf " %Lx->%Lx" source target)
          branches))

let test name ?executable text =
  Printf.printf "%s:\n" name;
  match samples ?executable text with
  | samples -> List.iter print_sample samples
  | exception Failure message -> Printf.printf "  error: %s\n" message

let () =
  test "samples with and without call chains"
    "  2 401234 0x401000/0x401100/P/-/-/0/COND/- 0x7f0000000000/0x401000/P/-/-/0\n\
     7\n\
     \t401567\n\
     \t7f0000000000\n\
    \ 0x402000/0x403000/P/-/-/0\n\
     0x404000/0x405000/P/-/-/0\n";
  test "garbage sample" "not a sample";
  test "garbage branch" "x/y/z";
  test "call chain without a sample" "\t401234"

(* Mappings of a position-independent executable in several processes, with a
   fork, an exec and foreign code. *)
let () =
  let executable : Perf_script.Executable.t =
    { path = "/bin/app.exe";
      address_of_offset =
        (fun offset ->
          if
            Int64.compare offset 0x1000L >= 0
            && Int64.compare offset 0x2000L < 0
          then Some (Int64.add 0x400000L offset)
          else None)
    }
  in
  test "translation" ~executable
    (String.concat "\n"
       [ "10 PERF_RECORD_COMM exec: app.exe:10/10";
         "10 PERF_RECORD_MMAP2 10/10: [0x55550000(0x1000) @ 0x1000 fd:01 1 2]: \
          r-xp /bin/app.exe";
         "10 2 55550020 0x55550010/0x55550004/P/-/-/0";
         "10 PERF_RECORD_FORK(11:11):(10:10)";
         "11 3 55550020 0x55550010/0x55550004/P/-/-/0";
         "12 PERF_RECORD_COMM exec: app.exe:12/12";
         "12 PERF_RECORD_MMAP2 12/12: [0x66660000(0x1000) @ 0x1000 fd:01 1 2]: \
          r-xp /bin/app.exe";
         "12 5 66660020 0x66660010/0x66660004/P/-/-/0";
         "12 7 7f000020 0x66660010/0x7f000004/P/-/-/0" ]);
  test "no mapping of the executable" ~executable
    "10 1 55550020 0x55550010/0x55550004/P/-/-/0"
