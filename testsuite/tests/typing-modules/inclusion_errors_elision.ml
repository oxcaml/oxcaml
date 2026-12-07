(* TEST
 flags = "-keep-original-error-size";
 oxpect;
*)


module A = struct
  type a and b and c and d
end

module type S = sig
  module B = A
end

module C : S = struct
  module B = struct
    type a and b and c and d and e and f and g and h
  end
end
[%%expect.error {|
File "_", lines 1-4, characters 15-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module B :
             sig type a and b and c and d and e and f and g and h end
         end
       is not included in
         S
       In module B:
       Modules do not match:
         sig
           type a = B.a
           and b = B.b
           and c = B.c
           and d = B.d
           and e = B.e
           and f = B.f
           and g = B.g
           and h = B.h
         end
       is not included in
         (module A)
|}]
[%%expect.type {|
|}]

module C : S = struct
  module B = struct
    type a and b and c and d and e and f and g and h
    and a_type_with_extremely_long_long_long_long_long_long_long_long_name
    and a_type_with_extremely_long_long_long_long_long_long_long_long_name0
  end
end
[%%expect.error {|
File "_", lines 1-6, characters 15-3:
Error: Signature mismatch:
       ...
       In module B:
       Modules do not match:
         sig
           type a = B.a
           and b = B.b
           and c = B.c
           and d = B.d
           and e = B.e
           and f = B.f
           and g = B.g
           and h = B.h
           and a_type_with_extremely_long_long_long_long_long_long_long_long_name =
               B.a_type_with_extremely_long_long_long_long_long_long_long_long_name
           and a_type_with_extremely_long_long_long_long_long_long_long_long_name0 =
               B.a_type_with_extremely_long_long_long_long_long_long_long_long_name0
         end
       is not included in
         (module A)
|}]
[%%expect.type {|
|}]

module A = struct
  type a and b and c and d
end

module type S = sig
  module type B = sig
    module C = A
  end
end

module D : S = struct
  module type B = sig
    module C: sig
      type a and b and c and d and e and f and g and h
    end
  end
end
[%%expect.error {|
File "_", lines 1-6, characters 15-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type B =
             sig
               module C :
                 sig type a and b and c and d and e and f and g and h end
             end
         end
       is not included in
         S
       Module type declarations do not match:
         module type B =
           sig
             module C :
               sig type a and b and c and d and e and f and g and h end
           end
       does not match
         module type B = sig module C = A end
       At position module type B = <here>
       Module types do not match:
         sig
           module C :
             sig type a and b and c and d and e and f and g and h end
         end
       is not equal to
         sig module C = A end
       At position module type B = sig module C : <here> end
       Modules do not match:
         sig
           type a = C.a
           and b = C.b
           and c = C.c
           and d = C.d
           and e = C.e
           and f = C.f
           and g = C.g
           and h = C.h
         end
       is not included in
         (module A)
|}]
[%%expect.type {|
|}]

module D : S = struct
  module type B = sig
    module C: sig
      type a and b and c and d and e and f and g and h
      and a_type_with_extremely_long_long_long_long_long_long_long_long_name
      and a_type_with_extremely_long_long_long_long_long_long_long_long_name0
    end
  end
end
[%%expect.error {|
File "_", lines 1-8, characters 15-3:
Error: Signature mismatch:
       ...
       ...
       ...
       At position module type B = sig module C : <here> end
       Modules do not match:
         sig
           type a = C.a
           and b = C.b
           and c = C.c
           and d = C.d
           and e = C.e
           and f = C.f
           and g = C.g
           and h = C.h
           and a_type_with_extremely_long_long_long_long_long_long_long_long_name =
               C.a_type_with_extremely_long_long_long_long_long_long_long_long_name
           and a_type_with_extremely_long_long_long_long_long_long_long_long_name0 =
               C.a_type_with_extremely_long_long_long_long_long_long_long_long_name0
         end
       is not included in
         (module A)
|}]
[%%expect.type {|
|}]
