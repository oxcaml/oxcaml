(* TEST
   flambda2;
   expect.opt with dump-simplify;
*)

(* A functional update of a record with at least [Config.max_young_wosize]
   fields copies the record and then writes the new fields. The translation
   chooses whether a write has a barrier from the new value only: the updates
   below change [poly] from a string to an integer, and write the integer
   without a barrier. The records are read from and written to references to
   keep their kinds out of the output. *)

type 'a t =
  { poly : 'a;
    int : int;
    f2 : int; f3 : int; f4 : int; f5 : int; f6 : int; f7 : int; f8 : int;
    f9 : int; f10 : int; f11 : int; f12 : int; f13 : int; f14 : int;
    f15 : int; f16 : int; f17 : int; f18 : int; f19 : int; f20 : int;
    f21 : int; f22 : int; f23 : int; f24 : int; f25 : int; f26 : int;
    f27 : int; f28 : int; f29 : int; f30 : int; f31 : int; f32 : int;
    f33 : int; f34 : int; f35 : int; f36 : int; f37 : int; f38 : int;
    f39 : int; f40 : int; f41 : int; f42 : int; f43 : int; f44 : int;
    f45 : int; f46 : int; f47 : int; f48 : int; f49 : int; f50 : int;
    f51 : int; f52 : int; f53 : int; f54 : int; f55 : int; f56 : int;
    f57 : int; f58 : int; f59 : int; f60 : int; f61 : int; f62 : int;
    f63 : int; f64 : int; f65 : int; f66 : int; f67 : int; f68 : int;
    f69 : int; f70 : int; f71 : int; f72 : int; f73 : int; f74 : int;
    f75 : int; f76 : int; f77 : int; f78 : int; f79 : int; f80 : int;
    f81 : int; f82 : int; f83 : int; f84 : int; f85 : int; f86 : int;
    f87 : int; f88 : int; f89 : int; f90 : int; f91 : int; f92 : int;
    f93 : int; f94 : int; f95 : int; f96 : int; f97 : int; f98 : int;
    f99 : int; f100 : int; f101 : int; f102 : int; f103 : int; f104 : int;
    f105 : int; f106 : int; f107 : int; f108 : int; f109 : int; f110 : int;
    f111 : int; f112 : int; f113 : int; f114 : int; f115 : int; f116 : int;
    f117 : int; f118 : int; f119 : int; f120 : int; f121 : int; f122 : int;
    f123 : int; f124 : int; f125 : int; f126 : int; f127 : int; f128 : int;
    f129 : int; f130 : int; f131 : int; f132 : int; f133 : int; f134 : int;
    f135 : int; f136 : int; f137 : int; f138 : int; f139 : int; f140 : int;
    f141 : int; f142 : int; f143 : int; f144 : int; f145 : int; f146 : int;
    f147 : int; f148 : int; f149 : int; f150 : int; f151 : int; f152 : int;
    f153 : int; f154 : int; f155 : int; f156 : int; f157 : int; f158 : int;
    f159 : int; f160 : int; f161 : int; f162 : int; f163 : int; f164 : int;
    f165 : int; f166 : int; f167 : int; f168 : int; f169 : int; f170 : int;
    f171 : int; f172 : int; f173 : int; f174 : int; f175 : int; f176 : int;
    f177 : int; f178 : int; f179 : int; f180 : int; f181 : int; f182 : int;
    f183 : int; f184 : int; f185 : int; f186 : int; f187 : int; f188 : int;
    f189 : int; f190 : int; f191 : int; f192 : int; f193 : int; f194 : int;
    f195 : int; f196 : int; f197 : int; f198 : int; f199 : int; f200 : int;
    f201 : int; f202 : int; f203 : int; f204 : int; f205 : int; f206 : int;
    f207 : int; f208 : int; f209 : int; f210 : int; f211 : int; f212 : int;
    f213 : int; f214 : int; f215 : int; f216 : int; f217 : int; f218 : int;
    f219 : int; f220 : int; f221 : int; f222 : int; f223 : int; f224 : int;
    f225 : int; f226 : int; f227 : int; f228 : int; f229 : int; f230 : int;
    f231 : int; f232 : int; f233 : int; f234 : int; f235 : int; f236 : int;
    f237 : int; f238 : int; f239 : int; f240 : int; f241 : int; f242 : int;
    f243 : int; f244 : int; f245 : int; f246 : int; f247 : int; f248 : int;
    f249 : int; f250 : int; f251 : int; f252 : int; f253 : int; f254 : int;
    f255 : int;
  }

let update (src : string t ref) (dst : int t ref) =
  dst := { !src with poly = 0; int = 1 }
[%%expect_fexpr Simplify{|
let code update_0 deleted in
let code loopify(never) size(25) newer_version_of(update_0)
      update_0_1 (src : val, dst : val)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let Pfield = %block_load.mut.[`0`] (src) in
  let newrecord = %duplicate_block.`0`.`256`.my_alloc_region (Pfield) in
  let Psetfield = %block_set.`imm`.[`1`] (newrecord, 1) in
  let Psetfield_1 = %block_set.`imm`.[`0`] (newrecord, 0) in
  let Psetfield_2 = %block_set.[`0`] (dst, newrecord) in
  goto ret (0)
in
let $update_2 = closure update_0_1 @update &toplevel in
let $. = Block 0 ($update_2) in
goto ret ($.)
|}]

type 'a mixed =
  { poly : 'a;
    int : int;
    f2 : float#; f3 : float#; f4 : float#; f5 : float#; f6 : float#;
    f7 : float#; f8 : float#; f9 : float#; f10 : float#; f11 : float#;
    f12 : float#; f13 : float#; f14 : float#; f15 : float#; f16 : float#;
    f17 : float#; f18 : float#; f19 : float#; f20 : float#; f21 : float#;
    f22 : float#; f23 : float#; f24 : float#; f25 : float#; f26 : float#;
    f27 : float#; f28 : float#; f29 : float#; f30 : float#; f31 : float#;
    f32 : float#; f33 : float#; f34 : float#; f35 : float#; f36 : float#;
    f37 : float#; f38 : float#; f39 : float#; f40 : float#; f41 : float#;
    f42 : float#; f43 : float#; f44 : float#; f45 : float#; f46 : float#;
    f47 : float#; f48 : float#; f49 : float#; f50 : float#; f51 : float#;
    f52 : float#; f53 : float#; f54 : float#; f55 : float#; f56 : float#;
    f57 : float#; f58 : float#; f59 : float#; f60 : float#; f61 : float#;
    f62 : float#; f63 : float#; f64 : float#; f65 : float#; f66 : float#;
    f67 : float#; f68 : float#; f69 : float#; f70 : float#; f71 : float#;
    f72 : float#; f73 : float#; f74 : float#; f75 : float#; f76 : float#;
    f77 : float#; f78 : float#; f79 : float#; f80 : float#; f81 : float#;
    f82 : float#; f83 : float#; f84 : float#; f85 : float#; f86 : float#;
    f87 : float#; f88 : float#; f89 : float#; f90 : float#; f91 : float#;
    f92 : float#; f93 : float#; f94 : float#; f95 : float#; f96 : float#;
    f97 : float#; f98 : float#; f99 : float#; f100 : float#; f101 : float#;
    f102 : float#; f103 : float#; f104 : float#; f105 : float#; f106 : float#;
    f107 : float#; f108 : float#; f109 : float#; f110 : float#; f111 : float#;
    f112 : float#; f113 : float#; f114 : float#; f115 : float#; f116 : float#;
    f117 : float#; f118 : float#; f119 : float#; f120 : float#; f121 : float#;
    f122 : float#; f123 : float#; f124 : float#; f125 : float#; f126 : float#;
    f127 : float#; f128 : float#; f129 : float#; f130 : float#; f131 : float#;
    f132 : float#; f133 : float#; f134 : float#; f135 : float#; f136 : float#;
    f137 : float#; f138 : float#; f139 : float#; f140 : float#; f141 : float#;
    f142 : float#; f143 : float#; f144 : float#; f145 : float#; f146 : float#;
    f147 : float#; f148 : float#; f149 : float#; f150 : float#; f151 : float#;
    f152 : float#; f153 : float#; f154 : float#; f155 : float#; f156 : float#;
    f157 : float#; f158 : float#; f159 : float#; f160 : float#; f161 : float#;
    f162 : float#; f163 : float#; f164 : float#; f165 : float#; f166 : float#;
    f167 : float#; f168 : float#; f169 : float#; f170 : float#; f171 : float#;
    f172 : float#; f173 : float#; f174 : float#; f175 : float#; f176 : float#;
    f177 : float#; f178 : float#; f179 : float#; f180 : float#; f181 : float#;
    f182 : float#; f183 : float#; f184 : float#; f185 : float#; f186 : float#;
    f187 : float#; f188 : float#; f189 : float#; f190 : float#; f191 : float#;
    f192 : float#; f193 : float#; f194 : float#; f195 : float#; f196 : float#;
    f197 : float#; f198 : float#; f199 : float#; f200 : float#; f201 : float#;
    f202 : float#; f203 : float#; f204 : float#; f205 : float#; f206 : float#;
    f207 : float#; f208 : float#; f209 : float#; f210 : float#; f211 : float#;
    f212 : float#; f213 : float#; f214 : float#; f215 : float#; f216 : float#;
    f217 : float#; f218 : float#; f219 : float#; f220 : float#; f221 : float#;
    f222 : float#; f223 : float#; f224 : float#; f225 : float#; f226 : float#;
    f227 : float#; f228 : float#; f229 : float#; f230 : float#; f231 : float#;
    f232 : float#; f233 : float#; f234 : float#; f235 : float#; f236 : float#;
    f237 : float#; f238 : float#; f239 : float#; f240 : float#; f241 : float#;
    f242 : float#; f243 : float#; f244 : float#; f245 : float#; f246 : float#;
    f247 : float#; f248 : float#; f249 : float#; f250 : float#; f251 : float#;
    f252 : float#; f253 : float#; f254 : float#; f255 : float#;
  }

let update_mixed (src : string mixed ref) (dst : int mixed ref) =
  dst := { !src with poly = 0; int = 1 }
[%%expect_fexpr Simplify{|
let code update_mixed_1 deleted in
let code loopify(never) size(19) newer_version_of(update_mixed_1)
      update_mixed_1_1 (src : val, dst : val)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let Pfield = %block_load.mut.[`0`] (src) in
  let newrecord = %duplicate_block.mixed.my_alloc_region (Pfield) in
  let Psetmixedfield =
    %block_set.mixed.`imm`.`2`.[`float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`].[`1`] (newrecord, 1)
  in
  let Psetmixedfield_1 =
    %block_set.mixed.`imm`.`2`.[`float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`, `float`, `float`, `float`, `float`, `float`, `float`, `float`,
      `float`].[`0`] (newrecord, 0)
  in
  let Psetfield = %block_set.[`0`] (dst, newrecord) in
  goto ret (0)
in
let $update_mixed_6 = closure update_mixed_1_1 @update_mixed &toplevel in
let $. = Block 0 ($update_mixed_6) in
goto ret ($.)
|}]
