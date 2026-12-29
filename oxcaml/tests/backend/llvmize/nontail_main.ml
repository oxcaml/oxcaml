let () =
  Printexc.record_backtrace true;
  (try Nontail.f 3 with Nontail.E -> Printexc.print_backtrace stdout);
  try Sys.with_async_exns Nontail.stack_overflow
  with Stack_overflow -> print_endline "Stack_overflow"
