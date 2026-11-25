module Fun = struct
  type 'f t =
    { name : string;
      mutable f : 'f;
      mutable defined : bool
    }
    constraint 'f = _ -> _

  let create ~name =
    { name;
      f =
        (fun _ -> Misc.fatal_errorf "Defined_later: %s is not yet defined" name);
      defined = false
    }

  let define_exn t f =
    if t.defined
    then Misc.fatal_errorf "Defined_later: %s is already defined" t.name;
    t.f <- f;
    t.defined <- true

  let get t x = t.f x
end

module Type = struct
  module type S = sig
    type t

    val define_exn : unit -> (t, 'a) Stdlib.Type.eq
  end

  module Make () = struct
    type t

    let defined = ref false

    let define_exn (type a) () : (t, a) Stdlib.Type.eq =
      if !defined then Misc.fatal_error "Defined_later: type is already defined";
      defined := true;
      Obj.magic Stdlib.Type.Equal
  end
end
