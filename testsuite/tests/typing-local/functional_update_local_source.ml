(* TEST
 modules = "functional_update_local_source_stubs.c";
 stack-allocation;
 native;
*)

(* A functional update of a record with at least [Config.max_young_wosize]
   fields, with a result on the heap, copies the record and then stores the
   new fields into the copy. It must do so only if the record is on the heap
   too. A record on the stack can have an overridden field that points to the
   stack, and the copy would hold that pointer until the store.

   Here the new field is computed by a function that raises after the major
   GC has started marking. A copy would exist at that point and would be on
   the mark stack. If it held the old field, a pointer to a stack-allocated
   tuple, the GC would follow that pointer after the exception handler has
   released the tuple. This test reuses that stack memory for integers that
   look like headers of unmarked blocks, and checks that the GC does not mark
   them.

   The check depends on the layout of the stack: if the integers did not
   cover the memory of the tuple, the test would pass without the fix too. *)

type 'a t =
  { x : 'a;
    f1 : int; f2 : int; f3 : int; f4 : int; f5 : int; f6 : int; f7 : int; f8
    : int; f9 : int; f10 : int; f11 : int; f12 : int; f13 : int; f14 : int;
    f15 : int; f16 : int; f17 : int; f18 : int; f19 : int; f20 : int; f21 :
    int; f22 : int; f23 : int; f24 : int; f25 : int; f26 : int; f27 : int;
    f28 : int; f29 : int; f30 : int; f31 : int; f32 : int; f33 : int; f34 :
    int; f35 : int; f36 : int; f37 : int; f38 : int; f39 : int; f40 : int;
    f41 : int; f42 : int; f43 : int; f44 : int; f45 : int; f46 : int; f47 :
    int; f48 : int; f49 : int; f50 : int; f51 : int; f52 : int; f53 : int;
    f54 : int; f55 : int; f56 : int; f57 : int; f58 : int; f59 : int; f60 :
    int; f61 : int; f62 : int; f63 : int; f64 : int; f65 : int; f66 : int;
    f67 : int; f68 : int; f69 : int; f70 : int; f71 : int; f72 : int; f73 :
    int; f74 : int; f75 : int; f76 : int; f77 : int; f78 : int; f79 : int;
    f80 : int; f81 : int; f82 : int; f83 : int; f84 : int; f85 : int; f86 :
    int; f87 : int; f88 : int; f89 : int; f90 : int; f91 : int; f92 : int;
    f93 : int; f94 : int; f95 : int; f96 : int; f97 : int; f98 : int; f99 :
    int; f100 : int; f101 : int; f102 : int; f103 : int; f104 : int; f105 :
    int; f106 : int; f107 : int; f108 : int; f109 : int; f110 : int; f111 :
    int; f112 : int; f113 : int; f114 : int; f115 : int; f116 : int; f117 :
    int; f118 : int; f119 : int; f120 : int; f121 : int; f122 : int; f123 :
    int; f124 : int; f125 : int; f126 : int; f127 : int; f128 : int; f129 :
    int; f130 : int; f131 : int; f132 : int; f133 : int; f134 : int; f135 :
    int; f136 : int; f137 : int; f138 : int; f139 : int; f140 : int; f141 :
    int; f142 : int; f143 : int; f144 : int; f145 : int; f146 : int; f147 :
    int; f148 : int; f149 : int; f150 : int; f151 : int; f152 : int; f153 :
    int; f154 : int; f155 : int; f156 : int; f157 : int; f158 : int; f159 :
    int; f160 : int; f161 : int; f162 : int; f163 : int; f164 : int; f165 :
    int; f166 : int; f167 : int; f168 : int; f169 : int; f170 : int; f171 :
    int; f172 : int; f173 : int; f174 : int; f175 : int; f176 : int; f177 :
    int; f178 : int; f179 : int; f180 : int; f181 : int; f182 : int; f183 :
    int; f184 : int; f185 : int; f186 : int; f187 : int; f188 : int; f189 :
    int; f190 : int; f191 : int; f192 : int; f193 : int; f194 : int; f195 :
    int; f196 : int; f197 : int; f198 : int; f199 : int; f200 : int; f201 :
    int; f202 : int; f203 : int; f204 : int; f205 : int; f206 : int; f207 :
    int; f208 : int; f209 : int; f210 : int; f211 : int; f212 : int; f213 :
    int; f214 : int; f215 : int; f216 : int; f217 : int; f218 : int; f219 :
    int; f220 : int; f221 : int; f222 : int; f223 : int; f224 : int; f225 :
    int; f226 : int; f227 : int; f228 : int; f229 : int; f230 : int; f231 :
    int; f232 : int; f233 : int; f234 : int; f235 : int; f236 : int; f237 :
    int; f238 : int; f239 : int; f240 : int; f241 : int; f242 : int; f243 :
    int; f244 : int; f245 : int; f246 : int; f247 : int; f248 : int; f249 :
    int; f250 : int; f251 : int; f252 : int; f253 : int; f254 : int; f255 :
    int; f256 : int; f257 : int;
  }

exception E

external marking_started : unit -> bool = "test_marking_started" [@@noalloc]
external unmarked_header_as_int : unit -> int = "test_unmarked_header_as_int"
  [@@noalloc]
external local_array : int -> 'a -> 'a array @ local = "caml_array_make_local"

let[@inline never] update (r : (int * int) t @ local) (f : unit -> int) : int t
  =
  { r with x = f () }

let[@inline never] go f =
  let s = stack_ (Sys.opaque_identity 1, 2) in
  let r =
    stack_
      { x = s;
      f1 = 0; f2 = 0; f3 = 0; f4 = 0; f5 = 0; f6 = 0; f7 = 0; f8 = 0; f9 = 0;
      f10 = 0; f11 = 0; f12 = 0; f13 = 0; f14 = 0; f15 = 0; f16 = 0; f17 = 0;
      f18 = 0; f19 = 0; f20 = 0; f21 = 0; f22 = 0; f23 = 0; f24 = 0; f25 = 0;
      f26 = 0; f27 = 0; f28 = 0; f29 = 0; f30 = 0; f31 = 0; f32 = 0; f33 = 0;
      f34 = 0; f35 = 0; f36 = 0; f37 = 0; f38 = 0; f39 = 0; f40 = 0; f41 = 0;
      f42 = 0; f43 = 0; f44 = 0; f45 = 0; f46 = 0; f47 = 0; f48 = 0; f49 = 0;
      f50 = 0; f51 = 0; f52 = 0; f53 = 0; f54 = 0; f55 = 0; f56 = 0; f57 = 0;
      f58 = 0; f59 = 0; f60 = 0; f61 = 0; f62 = 0; f63 = 0; f64 = 0; f65 = 0;
      f66 = 0; f67 = 0; f68 = 0; f69 = 0; f70 = 0; f71 = 0; f72 = 0; f73 = 0;
      f74 = 0; f75 = 0; f76 = 0; f77 = 0; f78 = 0; f79 = 0; f80 = 0; f81 = 0;
      f82 = 0; f83 = 0; f84 = 0; f85 = 0; f86 = 0; f87 = 0; f88 = 0; f89 = 0;
      f90 = 0; f91 = 0; f92 = 0; f93 = 0; f94 = 0; f95 = 0; f96 = 0; f97 = 0;
      f98 = 0; f99 = 0; f100 = 0; f101 = 0; f102 = 0; f103 = 0; f104 = 0; f105
      = 0; f106 = 0; f107 = 0; f108 = 0; f109 = 0; f110 = 0; f111 = 0; f112 =
      0; f113 = 0; f114 = 0; f115 = 0; f116 = 0; f117 = 0; f118 = 0; f119 = 0;
      f120 = 0; f121 = 0; f122 = 0; f123 = 0; f124 = 0; f125 = 0; f126 = 0;
      f127 = 0; f128 = 0; f129 = 0; f130 = 0; f131 = 0; f132 = 0; f133 = 0;
      f134 = 0; f135 = 0; f136 = 0; f137 = 0; f138 = 0; f139 = 0; f140 = 0;
      f141 = 0; f142 = 0; f143 = 0; f144 = 0; f145 = 0; f146 = 0; f147 = 0;
      f148 = 0; f149 = 0; f150 = 0; f151 = 0; f152 = 0; f153 = 0; f154 = 0;
      f155 = 0; f156 = 0; f157 = 0; f158 = 0; f159 = 0; f160 = 0; f161 = 0;
      f162 = 0; f163 = 0; f164 = 0; f165 = 0; f166 = 0; f167 = 0; f168 = 0;
      f169 = 0; f170 = 0; f171 = 0; f172 = 0; f173 = 0; f174 = 0; f175 = 0;
      f176 = 0; f177 = 0; f178 = 0; f179 = 0; f180 = 0; f181 = 0; f182 = 0;
      f183 = 0; f184 = 0; f185 = 0; f186 = 0; f187 = 0; f188 = 0; f189 = 0;
      f190 = 0; f191 = 0; f192 = 0; f193 = 0; f194 = 0; f195 = 0; f196 = 0;
      f197 = 0; f198 = 0; f199 = 0; f200 = 0; f201 = 0; f202 = 0; f203 = 0;
      f204 = 0; f205 = 0; f206 = 0; f207 = 0; f208 = 0; f209 = 0; f210 = 0;
      f211 = 0; f212 = 0; f213 = 0; f214 = 0; f215 = 0; f216 = 0; f217 = 0;
      f218 = 0; f219 = 0; f220 = 0; f221 = 0; f222 = 0; f223 = 0; f224 = 0;
      f225 = 0; f226 = 0; f227 = 0; f228 = 0; f229 = 0; f230 = 0; f231 = 0;
      f232 = 0; f233 = 0; f234 = 0; f235 = 0; f236 = 0; f237 = 0; f238 = 0;
      f239 = 0; f240 = 0; f241 = 0; f242 = 0; f243 = 0; f244 = 0; f245 = 0;
      f246 = 0; f247 = 0; f248 = 0; f249 = 0; f250 = 0; f251 = 0; f252 = 0;
      f253 = 0; f254 = 0; f255 = 0; f256 = 0; f257 = 0;
      }
  in
  let c = update r f in
  assert ((Sys.opaque_identity c).x = 0)

let[@inline never] reuse_stack_and_collect () =
  let v = Sys.opaque_identity (unmarked_header_as_int ()) in
  let a = local_array 300 v in
  Gc.full_major ();
  let changed = ref 0 in
  for i = 0 to 299 do
    if a.(i) <> v then incr changed
  done;
  !changed

let test ~raise_ =
  Gc.full_major ();
  assert (not (marking_started ()));
  (try
     go (fun () ->
       while not (marking_started ()) do
         ignore (Gc.major_slice 1 : int);
         Gc.minor ()
       done;
       if raise_ then raise E else 0)
   with
   | E -> ());
  Printf.printf "raise:%b the GC changed %d words of a stack-allocated array\n"
    raise_
    (reuse_stack_and_collect ())

let () =
  (* A large structure that the GC marks before it would scan a copy: the
     mark stack is last in, first out, and this frame is scanned after the
     frame of [update]. *)
  let big = Sys.opaque_identity (List.init 200_000 Fun.id) in
  for _ = 1 to 3 do
    test ~raise_:false;
    test ~raise_:true
  done;
  ignore (Sys.opaque_identity big : int list)
