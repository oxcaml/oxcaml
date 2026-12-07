(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

class virtual name =
object
end

and func (args_ty, ret_ty) =
object(self)
  inherit name

  val mutable memo_args = None

  method arguments =
    match memo_args with
    | Some xs -> xs
    | None ->
      let args = List.map (fun ty -> new argument(self, ty)) args_ty in
        memo_args <- Some args; args
end

and argument (func, ty) =
object
  inherit name
end
;;
[%%expect.error {|
Line 17, characters 50-54:
17 |       let args = List.map (fun ty -> new argument(self, ty)) args_ty in
                                                       ^^^^
Error: The value "self" has type "< arguments : 'a; .. >"
       but an expression was expected of type "'b"
       Self type cannot escape its class
|}]
[%%expect.warn {|
Line 17, characters 10-14:
17 |       let args = List.map (fun ty -> new argument(self, ty)) args_ty in
               ^^^^
Warning 26 [unused-var]: unused variable "args".
|}]
[%%expect.type {|

|}]
