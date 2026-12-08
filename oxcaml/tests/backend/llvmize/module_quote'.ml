(* The symbols of a module whose name has a quote are escaped, including those
   that LLVM's frametable printer defines from the module name (frametable,
   code_begin, data_begin...), which the startup file refers to *)

let r = ref [1; 2; 3]

let[@inline never] f x = List.map (fun y -> x + y) !r
