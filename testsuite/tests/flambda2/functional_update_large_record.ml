(* TEST
 flambda2;
 {
   native;
 } {
   flags = "-O3";
   native;
 } {
   flags = "-Oclassic";
   native;
 } {
   bytecode;
 }
*)

(* A functional update of a record with at least [Config.max_young_wosize]
   (256) fields, when the result is allocated on the heap, is compiled by
   copying the record and then writing the updated fields into the copy.

   Flambda 2 used to give the copy the type of the original record.  When that
   type described the contents of a field being updated, which happens when
   the original has been constructed or that field has been read in the same
   scope (perhaps after inlining), reads of the field from the copy were
   simplified to the contents of the field in the original.

   In each test below the result of the update is returned from a function, or
   is bound at toplevel, to ensure that it is allocated on the heap. *)

external box_float : float# -> float = "%box_float"

(* Records of values *)

type 'a boxed = {
  a0 : int; a1 : int; a2 : int; a3 : int; a4 : int; a5 : int; a6 : int;
  a7 : int; a8 : int; a9 : int; a10 : int; a11 : int; a12 : int; a13 : int;
  a14 : int; a15 : int; a16 : int; a17 : int; a18 : int; a19 : int; a20 : int;
  a21 : int; a22 : int; a23 : int; a24 : int; a25 : int; a26 : int; a27 : int;
  a28 : int; a29 : int; a30 : int; a31 : int; a32 : int; a33 : int; a34 : int;
  a35 : int; a36 : int; a37 : int; a38 : int; a39 : int; a40 : int; a41 : int;
  a42 : int; a43 : int; a44 : int; a45 : int; a46 : int; a47 : int; a48 : int;
  a49 : int; a50 : int; a51 : int; a52 : int; a53 : int; a54 : int; a55 : int;
  a56 : int; a57 : int; a58 : int; a59 : int; a60 : int; a61 : int; a62 : int;
  a63 : int; a64 : int; a65 : int; a66 : int; a67 : int; a68 : int; a69 : int;
  a70 : int; a71 : int; a72 : int; a73 : int; a74 : int; a75 : int; a76 : int;
  a77 : int; a78 : int; a79 : int; a80 : int; a81 : int; a82 : int; a83 : int;
  a84 : int; a85 : int; a86 : int; a87 : int; a88 : int; a89 : int; a90 : int;
  a91 : int; a92 : int; a93 : int; a94 : int; a95 : int; a96 : int; a97 : int;
  a98 : int; a99 : int; a100 : int; a101 : int; a102 : int; a103 : int;
  a104 : int; a105 : int; a106 : int; a107 : int; a108 : int; a109 : int;
  a110 : int; a111 : int; a112 : int; a113 : int; a114 : int; a115 : int;
  a116 : int; a117 : int; a118 : int; a119 : int; a120 : int; a121 : int;
  a122 : int; a123 : int; a124 : int; a125 : int; a126 : int; a127 : int;
  a128 : int; a129 : int; a130 : int; a131 : int; a132 : int; a133 : int;
  a134 : int; a135 : int; a136 : int; a137 : int; a138 : int; a139 : int;
  a140 : int; a141 : int; a142 : int; a143 : int; a144 : int; a145 : int;
  a146 : int; a147 : int; a148 : int; a149 : int; a150 : int; a151 : int;
  a152 : int; a153 : int; a154 : int; a155 : int; a156 : int; a157 : int;
  a158 : int; a159 : int; a160 : int; a161 : int; a162 : int; a163 : int;
  a164 : int; a165 : int; a166 : int; a167 : int; a168 : int; a169 : int;
  a170 : int; a171 : int; a172 : int; a173 : int; a174 : int; a175 : int;
  a176 : int; a177 : int; a178 : int; a179 : int; a180 : int; a181 : int;
  a182 : int; a183 : int; a184 : int; a185 : int; a186 : int; a187 : int;
  a188 : int; a189 : int; a190 : int; a191 : int; a192 : int; a193 : int;
  a194 : int; a195 : int; a196 : int; a197 : int; a198 : int; a199 : int;
  a200 : int; a201 : int; a202 : int; a203 : int; a204 : int; a205 : int;
  a206 : int; a207 : int; a208 : int; a209 : int; a210 : int; a211 : int;
  a212 : int; a213 : int; a214 : int; a215 : int; a216 : int; a217 : int;
  a218 : int; a219 : int; a220 : int; a221 : int; a222 : int; a223 : int;
  a224 : int; a225 : int; a226 : int; a227 : int; a228 : int; a229 : int;
  a230 : int; a231 : int; a232 : int; a233 : int; a234 : int; a235 : int;
  a236 : int; a237 : int; a238 : int; a239 : int; a240 : int; a241 : int;
  a242 : int; a243 : int; a244 : int; a245 : int; a246 : int; a247 : int;
  a248 : int; a249 : int; a250 : int; a251 : int; a252 : int; a253 : int;
  a254 : int; a255 : 'a;
}

let boxed = {
  a0 = 0; a1 = 1; a2 = 2; a3 = 3; a4 = 4; a5 = 5; a6 = 6; a7 = 7; a8 = 8;
  a9 = 9; a10 = 10; a11 = 11; a12 = 12; a13 = 13; a14 = 14; a15 = 15; a16 = 16;
  a17 = 17; a18 = 18; a19 = 19; a20 = 20; a21 = 21; a22 = 22; a23 = 23;
  a24 = 24; a25 = 25; a26 = 26; a27 = 27; a28 = 28; a29 = 29; a30 = 30;
  a31 = 31; a32 = 32; a33 = 33; a34 = 34; a35 = 35; a36 = 36; a37 = 37;
  a38 = 38; a39 = 39; a40 = 40; a41 = 41; a42 = 42; a43 = 43; a44 = 44;
  a45 = 45; a46 = 46; a47 = 47; a48 = 48; a49 = 49; a50 = 50; a51 = 51;
  a52 = 52; a53 = 53; a54 = 54; a55 = 55; a56 = 56; a57 = 57; a58 = 58;
  a59 = 59; a60 = 60; a61 = 61; a62 = 62; a63 = 63; a64 = 64; a65 = 65;
  a66 = 66; a67 = 67; a68 = 68; a69 = 69; a70 = 70; a71 = 71; a72 = 72;
  a73 = 73; a74 = 74; a75 = 75; a76 = 76; a77 = 77; a78 = 78; a79 = 79;
  a80 = 80; a81 = 81; a82 = 82; a83 = 83; a84 = 84; a85 = 85; a86 = 86;
  a87 = 87; a88 = 88; a89 = 89; a90 = 90; a91 = 91; a92 = 92; a93 = 93;
  a94 = 94; a95 = 95; a96 = 96; a97 = 97; a98 = 98; a99 = 99; a100 = 100;
  a101 = 101; a102 = 102; a103 = 103; a104 = 104; a105 = 105; a106 = 106;
  a107 = 107; a108 = 108; a109 = 109; a110 = 110; a111 = 111; a112 = 112;
  a113 = 113; a114 = 114; a115 = 115; a116 = 116; a117 = 117; a118 = 118;
  a119 = 119; a120 = 120; a121 = 121; a122 = 122; a123 = 123; a124 = 124;
  a125 = 125; a126 = 126; a127 = 127; a128 = 128; a129 = 129; a130 = 130;
  a131 = 131; a132 = 132; a133 = 133; a134 = 134; a135 = 135; a136 = 136;
  a137 = 137; a138 = 138; a139 = 139; a140 = 140; a141 = 141; a142 = 142;
  a143 = 143; a144 = 144; a145 = 145; a146 = 146; a147 = 147; a148 = 148;
  a149 = 149; a150 = 150; a151 = 151; a152 = 152; a153 = 153; a154 = 154;
  a155 = 155; a156 = 156; a157 = 157; a158 = 158; a159 = 159; a160 = 160;
  a161 = 161; a162 = 162; a163 = 163; a164 = 164; a165 = 165; a166 = 166;
  a167 = 167; a168 = 168; a169 = 169; a170 = 170; a171 = 171; a172 = 172;
  a173 = 173; a174 = 174; a175 = 175; a176 = 176; a177 = 177; a178 = 178;
  a179 = 179; a180 = 180; a181 = 181; a182 = 182; a183 = 183; a184 = 184;
  a185 = 185; a186 = 186; a187 = 187; a188 = 188; a189 = 189; a190 = 190;
  a191 = 191; a192 = 192; a193 = 193; a194 = 194; a195 = 195; a196 = 196;
  a197 = 197; a198 = 198; a199 = 199; a200 = 200; a201 = 201; a202 = 202;
  a203 = 203; a204 = 204; a205 = 205; a206 = 206; a207 = 207; a208 = 208;
  a209 = 209; a210 = 210; a211 = 211; a212 = 212; a213 = 213; a214 = 214;
  a215 = 215; a216 = 216; a217 = 217; a218 = 218; a219 = 219; a220 = 220;
  a221 = 221; a222 = 222; a223 = 223; a224 = 224; a225 = 225; a226 = 226;
  a227 = 227; a228 = 228; a229 = 229; a230 = 230; a231 = 231; a232 = 232;
  a233 = 233; a234 = 234; a235 = 235; a236 = 236; a237 = 237; a238 = 238;
  a239 = 239; a240 = 240; a241 = 241; a242 = 242; a243 = 243; a244 = 244;
  a245 = 245; a246 = 246; a247 = 247; a248 = 248; a249 = 249; a250 = 250;
  a251 = 251; a252 = 252; a253 = 253; a254 = 254; a255 = "original";
}

(* The original is a constant. *)
let boxed_toplevel = { boxed with a0 = 1000; a255 = "updated" }

let () =
  Printf.printf
    "boxed, toplevel: a0=%d a1=%d a255=%s (original: a0=%d a255=%s)\n"
    boxed_toplevel.a0 boxed_toplevel.a1 boxed_toplevel.a255 boxed.a0 boxed.a255

(* The original is a constant after inlining. *)
let[@inline] boxed_update r x s = { r with a0 = x; a255 = s }

let[@inline never] boxed_inlined x s =
  let r = boxed_update boxed x s in
  r.a0, r.a1, r.a255, r

let () =
  let a0, a1, a255, r = boxed_inlined 1001 "updated" in
  Printf.printf
    "boxed, inlined: a0=%d a1=%d a255=%s (from caller: a0=%d a255=%s)\n" a0 a1
    a255 r.a0 r.a255

(* The fields being updated have already been read from the original. *)
let[@inline never] boxed_after_read r x s =
  let old_a0 = r.a0 in
  let old_a255 = r.a255 in
  let r' = { r with a0 = x; a255 = s } in
  old_a0, old_a255, r'.a0, r'.a255, r'

let () =
  let old_a0, old_a255, a0, a255, r = boxed_after_read boxed 1002 "updated" in
  Printf.printf
    "boxed, after read: a0=%d a255=%s (old: a0=%d a255=%s) (from caller: \
     a0=%d a255=%s)\n"
    a0 a255 old_a0 old_a255 r.a0 r.a255

(* The new contents of a field are computed from the old contents, twice. *)
let[@inline never] boxed_twice r =
  let r1 = { r with a0 = r.a0 + 1 } in
  let r2 = { r with a0 = r.a0 + 2 } in
  r1.a0, r2.a0, r1, r2

let () =
  let a0_1, a0_2, r1, r2 = boxed_twice boxed in
  Printf.printf "boxed, twice: a0=%d a0=%d (from caller: a0=%d a0=%d)\n" a0_1
    a0_2 r1.a0 r2.a0

(* An update of the result of an update, where the field being updated has
   been read from that result. *)
let[@inline never] boxed_chain r =
  let r1 = { r with a0 = 10 } in
  let a0_1 = r1.a0 in
  let r2 = { r1 with a0 = a0_1 + 1 } in
  let a0_2 = r2.a0 in
  let r3 = { r2 with a0 = a0_2 + 1; a1 = a0_1 } in
  a0_1, a0_2, r3.a0, r3.a1, r1, r2, r3

let () =
  let a0_1, a0_2, a0_3, a1_3, r1, r2, r3 = boxed_chain boxed in
  Printf.printf
    "boxed, chain: a0=%d a0=%d a0=%d a1=%d (from caller: a0=%d a0=%d a0=%d \
     a1=%d)\n"
    a0_1 a0_2 a0_3 a1_3 r1.a0 r2.a0 r3.a0 r3.a1

(* The update is in one branch of a conditional. *)
let[@inline] boxed_decrement r =
  if r.a0 > 0 then { r with a0 = r.a0 - 1 } else r

let[@inline never] boxed_join r =
  let r' = boxed_decrement r in
  r'.a0, r'

let () =
  let a0, r = boxed_join { boxed with a0 = 5 } in
  Printf.printf "boxed, join: a0=%d (from caller: a0=%d)\n" a0 r.a0

(* The update is in a loop.  [fuel] ensures that the loop terminates even if
   the updates of [a0] are not seen. *)
let rec boxed_loop r fuel =
  if r.a0 = 0 || fuel = 0
  then r, fuel
  else boxed_loop { r with a0 = r.a0 - 1; a1 = r.a1 + 1 } (fuel - 1)

let () =
  let r, fuel = boxed_loop { boxed with a0 = 5 } 100 in
  Printf.printf "boxed, loop: a0=%d a1=%d fuel=%d\n" r.a0 r.a1 fuel

(* Records of floats *)

type floats = {
  d0 : float; d1 : float; d2 : float; d3 : float; d4 : float; d5 : float;
  d6 : float; d7 : float; d8 : float; d9 : float; d10 : float; d11 : float;
  d12 : float; d13 : float; d14 : float; d15 : float; d16 : float; d17 : float;
  d18 : float; d19 : float; d20 : float; d21 : float; d22 : float; d23 : float;
  d24 : float; d25 : float; d26 : float; d27 : float; d28 : float; d29 : float;
  d30 : float; d31 : float; d32 : float; d33 : float; d34 : float; d35 : float;
  d36 : float; d37 : float; d38 : float; d39 : float; d40 : float; d41 : float;
  d42 : float; d43 : float; d44 : float; d45 : float; d46 : float; d47 : float;
  d48 : float; d49 : float; d50 : float; d51 : float; d52 : float; d53 : float;
  d54 : float; d55 : float; d56 : float; d57 : float; d58 : float; d59 : float;
  d60 : float; d61 : float; d62 : float; d63 : float; d64 : float; d65 : float;
  d66 : float; d67 : float; d68 : float; d69 : float; d70 : float; d71 : float;
  d72 : float; d73 : float; d74 : float; d75 : float; d76 : float; d77 : float;
  d78 : float; d79 : float; d80 : float; d81 : float; d82 : float; d83 : float;
  d84 : float; d85 : float; d86 : float; d87 : float; d88 : float; d89 : float;
  d90 : float; d91 : float; d92 : float; d93 : float; d94 : float; d95 : float;
  d96 : float; d97 : float; d98 : float; d99 : float; d100 : float;
  d101 : float; d102 : float; d103 : float; d104 : float; d105 : float;
  d106 : float; d107 : float; d108 : float; d109 : float; d110 : float;
  d111 : float; d112 : float; d113 : float; d114 : float; d115 : float;
  d116 : float; d117 : float; d118 : float; d119 : float; d120 : float;
  d121 : float; d122 : float; d123 : float; d124 : float; d125 : float;
  d126 : float; d127 : float; d128 : float; d129 : float; d130 : float;
  d131 : float; d132 : float; d133 : float; d134 : float; d135 : float;
  d136 : float; d137 : float; d138 : float; d139 : float; d140 : float;
  d141 : float; d142 : float; d143 : float; d144 : float; d145 : float;
  d146 : float; d147 : float; d148 : float; d149 : float; d150 : float;
  d151 : float; d152 : float; d153 : float; d154 : float; d155 : float;
  d156 : float; d157 : float; d158 : float; d159 : float; d160 : float;
  d161 : float; d162 : float; d163 : float; d164 : float; d165 : float;
  d166 : float; d167 : float; d168 : float; d169 : float; d170 : float;
  d171 : float; d172 : float; d173 : float; d174 : float; d175 : float;
  d176 : float; d177 : float; d178 : float; d179 : float; d180 : float;
  d181 : float; d182 : float; d183 : float; d184 : float; d185 : float;
  d186 : float; d187 : float; d188 : float; d189 : float; d190 : float;
  d191 : float; d192 : float; d193 : float; d194 : float; d195 : float;
  d196 : float; d197 : float; d198 : float; d199 : float; d200 : float;
  d201 : float; d202 : float; d203 : float; d204 : float; d205 : float;
  d206 : float; d207 : float; d208 : float; d209 : float; d210 : float;
  d211 : float; d212 : float; d213 : float; d214 : float; d215 : float;
  d216 : float; d217 : float; d218 : float; d219 : float; d220 : float;
  d221 : float; d222 : float; d223 : float; d224 : float; d225 : float;
  d226 : float; d227 : float; d228 : float; d229 : float; d230 : float;
  d231 : float; d232 : float; d233 : float; d234 : float; d235 : float;
  d236 : float; d237 : float; d238 : float; d239 : float; d240 : float;
  d241 : float; d242 : float; d243 : float; d244 : float; d245 : float;
  d246 : float; d247 : float; d248 : float; d249 : float; d250 : float;
  d251 : float; d252 : float; d253 : float; d254 : float; d255 : float;
}

let floats = {
  d0 = 0.; d1 = 1.; d2 = 2.; d3 = 3.; d4 = 4.; d5 = 5.; d6 = 6.; d7 = 7.;
  d8 = 8.; d9 = 9.; d10 = 10.; d11 = 11.; d12 = 12.; d13 = 13.; d14 = 14.;
  d15 = 15.; d16 = 16.; d17 = 17.; d18 = 18.; d19 = 19.; d20 = 20.; d21 = 21.;
  d22 = 22.; d23 = 23.; d24 = 24.; d25 = 25.; d26 = 26.; d27 = 27.; d28 = 28.;
  d29 = 29.; d30 = 30.; d31 = 31.; d32 = 32.; d33 = 33.; d34 = 34.; d35 = 35.;
  d36 = 36.; d37 = 37.; d38 = 38.; d39 = 39.; d40 = 40.; d41 = 41.; d42 = 42.;
  d43 = 43.; d44 = 44.; d45 = 45.; d46 = 46.; d47 = 47.; d48 = 48.; d49 = 49.;
  d50 = 50.; d51 = 51.; d52 = 52.; d53 = 53.; d54 = 54.; d55 = 55.; d56 = 56.;
  d57 = 57.; d58 = 58.; d59 = 59.; d60 = 60.; d61 = 61.; d62 = 62.; d63 = 63.;
  d64 = 64.; d65 = 65.; d66 = 66.; d67 = 67.; d68 = 68.; d69 = 69.; d70 = 70.;
  d71 = 71.; d72 = 72.; d73 = 73.; d74 = 74.; d75 = 75.; d76 = 76.; d77 = 77.;
  d78 = 78.; d79 = 79.; d80 = 80.; d81 = 81.; d82 = 82.; d83 = 83.; d84 = 84.;
  d85 = 85.; d86 = 86.; d87 = 87.; d88 = 88.; d89 = 89.; d90 = 90.; d91 = 91.;
  d92 = 92.; d93 = 93.; d94 = 94.; d95 = 95.; d96 = 96.; d97 = 97.; d98 = 98.;
  d99 = 99.; d100 = 100.; d101 = 101.; d102 = 102.; d103 = 103.; d104 = 104.;
  d105 = 105.; d106 = 106.; d107 = 107.; d108 = 108.; d109 = 109.; d110 = 110.;
  d111 = 111.; d112 = 112.; d113 = 113.; d114 = 114.; d115 = 115.; d116 = 116.;
  d117 = 117.; d118 = 118.; d119 = 119.; d120 = 120.; d121 = 121.; d122 = 122.;
  d123 = 123.; d124 = 124.; d125 = 125.; d126 = 126.; d127 = 127.; d128 = 128.;
  d129 = 129.; d130 = 130.; d131 = 131.; d132 = 132.; d133 = 133.; d134 = 134.;
  d135 = 135.; d136 = 136.; d137 = 137.; d138 = 138.; d139 = 139.; d140 = 140.;
  d141 = 141.; d142 = 142.; d143 = 143.; d144 = 144.; d145 = 145.; d146 = 146.;
  d147 = 147.; d148 = 148.; d149 = 149.; d150 = 150.; d151 = 151.; d152 = 152.;
  d153 = 153.; d154 = 154.; d155 = 155.; d156 = 156.; d157 = 157.; d158 = 158.;
  d159 = 159.; d160 = 160.; d161 = 161.; d162 = 162.; d163 = 163.; d164 = 164.;
  d165 = 165.; d166 = 166.; d167 = 167.; d168 = 168.; d169 = 169.; d170 = 170.;
  d171 = 171.; d172 = 172.; d173 = 173.; d174 = 174.; d175 = 175.; d176 = 176.;
  d177 = 177.; d178 = 178.; d179 = 179.; d180 = 180.; d181 = 181.; d182 = 182.;
  d183 = 183.; d184 = 184.; d185 = 185.; d186 = 186.; d187 = 187.; d188 = 188.;
  d189 = 189.; d190 = 190.; d191 = 191.; d192 = 192.; d193 = 193.; d194 = 194.;
  d195 = 195.; d196 = 196.; d197 = 197.; d198 = 198.; d199 = 199.; d200 = 200.;
  d201 = 201.; d202 = 202.; d203 = 203.; d204 = 204.; d205 = 205.; d206 = 206.;
  d207 = 207.; d208 = 208.; d209 = 209.; d210 = 210.; d211 = 211.; d212 = 212.;
  d213 = 213.; d214 = 214.; d215 = 215.; d216 = 216.; d217 = 217.; d218 = 218.;
  d219 = 219.; d220 = 220.; d221 = 221.; d222 = 222.; d223 = 223.; d224 = 224.;
  d225 = 225.; d226 = 226.; d227 = 227.; d228 = 228.; d229 = 229.; d230 = 230.;
  d231 = 231.; d232 = 232.; d233 = 233.; d234 = 234.; d235 = 235.; d236 = 236.;
  d237 = 237.; d238 = 238.; d239 = 239.; d240 = 240.; d241 = 241.; d242 = 242.;
  d243 = 243.; d244 = 244.; d245 = 245.; d246 = 246.; d247 = 247.; d248 = 248.;
  d249 = 249.; d250 = 250.; d251 = 251.; d252 = 252.; d253 = 253.; d254 = 254.;
  d255 = 255.;
}

let floats_toplevel = { floats with d0 = 1000.; d255 = 2000. }

let () =
  Printf.printf
    "floats, toplevel: d0=%.1f d1=%.1f d255=%.1f (original: d0=%.1f)\n"
    floats_toplevel.d0 floats_toplevel.d1 floats_toplevel.d255 floats.d0

let[@inline never] floats_after_read r x =
  let old_d0 = r.d0 in
  let r' = { r with d0 = x } in
  old_d0, r'.d0, r'

let () =
  let old_d0, d0, r = floats_after_read floats 1001. in
  Printf.printf
    "floats, after read: d0=%.1f (old: d0=%.1f) (from caller: d0=%.1f)\n" d0
    old_d0 r.d0

(* Mixed records *)

type mixed = {
  m0 : int; m1 : int; m2 : int; m3 : int; m4 : int; m5 : int; m6 : int;
  m7 : int; m8 : int; m9 : int; m10 : int; m11 : int; m12 : int; m13 : int;
  m14 : int; m15 : int; m16 : int; m17 : int; m18 : int; m19 : int; m20 : int;
  m21 : int; m22 : int; m23 : int; m24 : int; m25 : int; m26 : int; m27 : int;
  m28 : int; m29 : int; m30 : int; m31 : int; m32 : int; m33 : int; m34 : int;
  m35 : int; m36 : int; m37 : int; m38 : int; m39 : int; m40 : int; m41 : int;
  m42 : int; m43 : int; m44 : int; m45 : int; m46 : int; m47 : int; m48 : int;
  m49 : int; m50 : int; m51 : int; m52 : int; m53 : int; m54 : int; m55 : int;
  m56 : int; m57 : int; m58 : int; m59 : int; m60 : int; m61 : int; m62 : int;
  m63 : int; m64 : int; m65 : int; m66 : int; m67 : int; m68 : int; m69 : int;
  m70 : int; m71 : int; m72 : int; m73 : int; m74 : int; m75 : int; m76 : int;
  m77 : int; m78 : int; m79 : int; m80 : int; m81 : int; m82 : int; m83 : int;
  m84 : int; m85 : int; m86 : int; m87 : int; m88 : int; m89 : int; m90 : int;
  m91 : int; m92 : int; m93 : int; m94 : int; m95 : int; m96 : int; m97 : int;
  m98 : int; m99 : int; m100 : int; m101 : int; m102 : int; m103 : int;
  m104 : int; m105 : int; m106 : int; m107 : int; m108 : int; m109 : int;
  m110 : int; m111 : int; m112 : int; m113 : int; m114 : int; m115 : int;
  m116 : int; m117 : int; m118 : int; m119 : int; m120 : int; m121 : int;
  m122 : int; m123 : int; m124 : int; m125 : int; m126 : int; m127 : int;
  m128 : int; m129 : int; m130 : int; m131 : int; m132 : int; m133 : int;
  m134 : int; m135 : int; m136 : int; m137 : int; m138 : int; m139 : int;
  m140 : int; m141 : int; m142 : int; m143 : int; m144 : int; m145 : int;
  m146 : int; m147 : int; m148 : int; m149 : int; m150 : int; m151 : int;
  m152 : int; m153 : int; m154 : int; m155 : int; m156 : int; m157 : int;
  m158 : int; m159 : int; m160 : int; m161 : int; m162 : int; m163 : int;
  m164 : int; m165 : int; m166 : int; m167 : int; m168 : int; m169 : int;
  m170 : int; m171 : int; m172 : int; m173 : int; m174 : int; m175 : int;
  m176 : int; m177 : int; m178 : int; m179 : int; m180 : int; m181 : int;
  m182 : int; m183 : int; m184 : int; m185 : int; m186 : int; m187 : int;
  m188 : int; m189 : int; m190 : int; m191 : int; m192 : int; m193 : int;
  m194 : int; m195 : int; m196 : int; m197 : int; m198 : int; m199 : int;
  m200 : int; m201 : int; m202 : int; m203 : int; m204 : int; m205 : int;
  m206 : int; m207 : int; m208 : int; m209 : int; m210 : int; m211 : int;
  m212 : int; m213 : int; m214 : int; m215 : int; m216 : int; m217 : int;
  m218 : int; m219 : int; m220 : int; m221 : int; m222 : int; m223 : int;
  m224 : int; m225 : int; m226 : int; m227 : int; m228 : int; m229 : int;
  m230 : int; m231 : int; m232 : int; m233 : int; m234 : int; m235 : int;
  m236 : int; m237 : int; m238 : int; m239 : int; m240 : int; m241 : int;
  m242 : int; m243 : int; m244 : int; m245 : int; m246 : int; m247 : int;
  m248 : int; m249 : int; m250 : int; m251 : int; m252 : int; m253 : int;
  m254 : float#; m255 : float#;
}

let mixed = {
  m0 = 0; m1 = 1; m2 = 2; m3 = 3; m4 = 4; m5 = 5; m6 = 6; m7 = 7; m8 = 8;
  m9 = 9; m10 = 10; m11 = 11; m12 = 12; m13 = 13; m14 = 14; m15 = 15; m16 = 16;
  m17 = 17; m18 = 18; m19 = 19; m20 = 20; m21 = 21; m22 = 22; m23 = 23;
  m24 = 24; m25 = 25; m26 = 26; m27 = 27; m28 = 28; m29 = 29; m30 = 30;
  m31 = 31; m32 = 32; m33 = 33; m34 = 34; m35 = 35; m36 = 36; m37 = 37;
  m38 = 38; m39 = 39; m40 = 40; m41 = 41; m42 = 42; m43 = 43; m44 = 44;
  m45 = 45; m46 = 46; m47 = 47; m48 = 48; m49 = 49; m50 = 50; m51 = 51;
  m52 = 52; m53 = 53; m54 = 54; m55 = 55; m56 = 56; m57 = 57; m58 = 58;
  m59 = 59; m60 = 60; m61 = 61; m62 = 62; m63 = 63; m64 = 64; m65 = 65;
  m66 = 66; m67 = 67; m68 = 68; m69 = 69; m70 = 70; m71 = 71; m72 = 72;
  m73 = 73; m74 = 74; m75 = 75; m76 = 76; m77 = 77; m78 = 78; m79 = 79;
  m80 = 80; m81 = 81; m82 = 82; m83 = 83; m84 = 84; m85 = 85; m86 = 86;
  m87 = 87; m88 = 88; m89 = 89; m90 = 90; m91 = 91; m92 = 92; m93 = 93;
  m94 = 94; m95 = 95; m96 = 96; m97 = 97; m98 = 98; m99 = 99; m100 = 100;
  m101 = 101; m102 = 102; m103 = 103; m104 = 104; m105 = 105; m106 = 106;
  m107 = 107; m108 = 108; m109 = 109; m110 = 110; m111 = 111; m112 = 112;
  m113 = 113; m114 = 114; m115 = 115; m116 = 116; m117 = 117; m118 = 118;
  m119 = 119; m120 = 120; m121 = 121; m122 = 122; m123 = 123; m124 = 124;
  m125 = 125; m126 = 126; m127 = 127; m128 = 128; m129 = 129; m130 = 130;
  m131 = 131; m132 = 132; m133 = 133; m134 = 134; m135 = 135; m136 = 136;
  m137 = 137; m138 = 138; m139 = 139; m140 = 140; m141 = 141; m142 = 142;
  m143 = 143; m144 = 144; m145 = 145; m146 = 146; m147 = 147; m148 = 148;
  m149 = 149; m150 = 150; m151 = 151; m152 = 152; m153 = 153; m154 = 154;
  m155 = 155; m156 = 156; m157 = 157; m158 = 158; m159 = 159; m160 = 160;
  m161 = 161; m162 = 162; m163 = 163; m164 = 164; m165 = 165; m166 = 166;
  m167 = 167; m168 = 168; m169 = 169; m170 = 170; m171 = 171; m172 = 172;
  m173 = 173; m174 = 174; m175 = 175; m176 = 176; m177 = 177; m178 = 178;
  m179 = 179; m180 = 180; m181 = 181; m182 = 182; m183 = 183; m184 = 184;
  m185 = 185; m186 = 186; m187 = 187; m188 = 188; m189 = 189; m190 = 190;
  m191 = 191; m192 = 192; m193 = 193; m194 = 194; m195 = 195; m196 = 196;
  m197 = 197; m198 = 198; m199 = 199; m200 = 200; m201 = 201; m202 = 202;
  m203 = 203; m204 = 204; m205 = 205; m206 = 206; m207 = 207; m208 = 208;
  m209 = 209; m210 = 210; m211 = 211; m212 = 212; m213 = 213; m214 = 214;
  m215 = 215; m216 = 216; m217 = 217; m218 = 218; m219 = 219; m220 = 220;
  m221 = 221; m222 = 222; m223 = 223; m224 = 224; m225 = 225; m226 = 226;
  m227 = 227; m228 = 228; m229 = 229; m230 = 230; m231 = 231; m232 = 232;
  m233 = 233; m234 = 234; m235 = 235; m236 = 236; m237 = 237; m238 = 238;
  m239 = 239; m240 = 240; m241 = 241; m242 = 242; m243 = 243; m244 = 244;
  m245 = 245; m246 = 246; m247 = 247; m248 = 248; m249 = 249; m250 = 250;
  m251 = 251; m252 = 252; m253 = 253; m254 = #254.; m255 = #255.;
}

let mixed_toplevel = { mixed with m0 = 1000; m255 = #2000. }

let () =
  Printf.printf
    "mixed, toplevel: m0=%d m1=%d m254=%.1f m255=%.1f (original: m0=%d \
     m255=%.1f)\n"
    mixed_toplevel.m0 mixed_toplevel.m1
    (box_float mixed_toplevel.m254)
    (box_float mixed_toplevel.m255)
    mixed.m0 (box_float mixed.m255)

let[@inline never] mixed_after_read r x y =
  let old_m0 = r.m0 in
  let old_m255 = box_float r.m255 in
  let r' = { r with m0 = x; m255 = y } in
  old_m0, old_m255, r'.m0, box_float r'.m255, r'

let () =
  let old_m0, old_m255, m0, m255, r = mixed_after_read mixed 1001 #2001. in
  Printf.printf
    "mixed, after read: m0=%d m255=%.1f (old: m0=%d m255=%.1f) (from caller: \
     m0=%d m255=%.1f)\n"
    m0 m255 old_m0 old_m255 r.m0 (box_float r.m255)

(* Inlined records, with a non-zero tag *)

type inlined =
  | Other of int
  | Inlined of {
      i0 : int; i1 : int; i2 : int; i3 : int; i4 : int; i5 : int; i6 : int;
      i7 : int; i8 : int; i9 : int; i10 : int; i11 : int; i12 : int; i13 : int;
      i14 : int; i15 : int; i16 : int; i17 : int; i18 : int; i19 : int;
      i20 : int; i21 : int; i22 : int; i23 : int; i24 : int; i25 : int;
      i26 : int; i27 : int; i28 : int; i29 : int; i30 : int; i31 : int;
      i32 : int; i33 : int; i34 : int; i35 : int; i36 : int; i37 : int;
      i38 : int; i39 : int; i40 : int; i41 : int; i42 : int; i43 : int;
      i44 : int; i45 : int; i46 : int; i47 : int; i48 : int; i49 : int;
      i50 : int; i51 : int; i52 : int; i53 : int; i54 : int; i55 : int;
      i56 : int; i57 : int; i58 : int; i59 : int; i60 : int; i61 : int;
      i62 : int; i63 : int; i64 : int; i65 : int; i66 : int; i67 : int;
      i68 : int; i69 : int; i70 : int; i71 : int; i72 : int; i73 : int;
      i74 : int; i75 : int; i76 : int; i77 : int; i78 : int; i79 : int;
      i80 : int; i81 : int; i82 : int; i83 : int; i84 : int; i85 : int;
      i86 : int; i87 : int; i88 : int; i89 : int; i90 : int; i91 : int;
      i92 : int; i93 : int; i94 : int; i95 : int; i96 : int; i97 : int;
      i98 : int; i99 : int; i100 : int; i101 : int; i102 : int; i103 : int;
      i104 : int; i105 : int; i106 : int; i107 : int; i108 : int; i109 : int;
      i110 : int; i111 : int; i112 : int; i113 : int; i114 : int; i115 : int;
      i116 : int; i117 : int; i118 : int; i119 : int; i120 : int; i121 : int;
      i122 : int; i123 : int; i124 : int; i125 : int; i126 : int; i127 : int;
      i128 : int; i129 : int; i130 : int; i131 : int; i132 : int; i133 : int;
      i134 : int; i135 : int; i136 : int; i137 : int; i138 : int; i139 : int;
      i140 : int; i141 : int; i142 : int; i143 : int; i144 : int; i145 : int;
      i146 : int; i147 : int; i148 : int; i149 : int; i150 : int; i151 : int;
      i152 : int; i153 : int; i154 : int; i155 : int; i156 : int; i157 : int;
      i158 : int; i159 : int; i160 : int; i161 : int; i162 : int; i163 : int;
      i164 : int; i165 : int; i166 : int; i167 : int; i168 : int; i169 : int;
      i170 : int; i171 : int; i172 : int; i173 : int; i174 : int; i175 : int;
      i176 : int; i177 : int; i178 : int; i179 : int; i180 : int; i181 : int;
      i182 : int; i183 : int; i184 : int; i185 : int; i186 : int; i187 : int;
      i188 : int; i189 : int; i190 : int; i191 : int; i192 : int; i193 : int;
      i194 : int; i195 : int; i196 : int; i197 : int; i198 : int; i199 : int;
      i200 : int; i201 : int; i202 : int; i203 : int; i204 : int; i205 : int;
      i206 : int; i207 : int; i208 : int; i209 : int; i210 : int; i211 : int;
      i212 : int; i213 : int; i214 : int; i215 : int; i216 : int; i217 : int;
      i218 : int; i219 : int; i220 : int; i221 : int; i222 : int; i223 : int;
      i224 : int; i225 : int; i226 : int; i227 : int; i228 : int; i229 : int;
      i230 : int; i231 : int; i232 : int; i233 : int; i234 : int; i235 : int;
      i236 : int; i237 : int; i238 : int; i239 : int; i240 : int; i241 : int;
      i242 : int; i243 : int; i244 : int; i245 : int; i246 : int; i247 : int;
      i248 : int; i249 : int; i250 : int; i251 : int; i252 : int; i253 : int;
      i254 : int; i255 : int;
    }

let inlined =
  Inlined {
    i0 = 0; i1 = 1; i2 = 2; i3 = 3; i4 = 4; i5 = 5; i6 = 6; i7 = 7; i8 = 8;
    i9 = 9; i10 = 10; i11 = 11; i12 = 12; i13 = 13; i14 = 14; i15 = 15;
    i16 = 16; i17 = 17; i18 = 18; i19 = 19; i20 = 20; i21 = 21; i22 = 22;
    i23 = 23; i24 = 24; i25 = 25; i26 = 26; i27 = 27; i28 = 28; i29 = 29;
    i30 = 30; i31 = 31; i32 = 32; i33 = 33; i34 = 34; i35 = 35; i36 = 36;
    i37 = 37; i38 = 38; i39 = 39; i40 = 40; i41 = 41; i42 = 42; i43 = 43;
    i44 = 44; i45 = 45; i46 = 46; i47 = 47; i48 = 48; i49 = 49; i50 = 50;
    i51 = 51; i52 = 52; i53 = 53; i54 = 54; i55 = 55; i56 = 56; i57 = 57;
    i58 = 58; i59 = 59; i60 = 60; i61 = 61; i62 = 62; i63 = 63; i64 = 64;
    i65 = 65; i66 = 66; i67 = 67; i68 = 68; i69 = 69; i70 = 70; i71 = 71;
    i72 = 72; i73 = 73; i74 = 74; i75 = 75; i76 = 76; i77 = 77; i78 = 78;
    i79 = 79; i80 = 80; i81 = 81; i82 = 82; i83 = 83; i84 = 84; i85 = 85;
    i86 = 86; i87 = 87; i88 = 88; i89 = 89; i90 = 90; i91 = 91; i92 = 92;
    i93 = 93; i94 = 94; i95 = 95; i96 = 96; i97 = 97; i98 = 98; i99 = 99;
    i100 = 100; i101 = 101; i102 = 102; i103 = 103; i104 = 104; i105 = 105;
    i106 = 106; i107 = 107; i108 = 108; i109 = 109; i110 = 110; i111 = 111;
    i112 = 112; i113 = 113; i114 = 114; i115 = 115; i116 = 116; i117 = 117;
    i118 = 118; i119 = 119; i120 = 120; i121 = 121; i122 = 122; i123 = 123;
    i124 = 124; i125 = 125; i126 = 126; i127 = 127; i128 = 128; i129 = 129;
    i130 = 130; i131 = 131; i132 = 132; i133 = 133; i134 = 134; i135 = 135;
    i136 = 136; i137 = 137; i138 = 138; i139 = 139; i140 = 140; i141 = 141;
    i142 = 142; i143 = 143; i144 = 144; i145 = 145; i146 = 146; i147 = 147;
    i148 = 148; i149 = 149; i150 = 150; i151 = 151; i152 = 152; i153 = 153;
    i154 = 154; i155 = 155; i156 = 156; i157 = 157; i158 = 158; i159 = 159;
    i160 = 160; i161 = 161; i162 = 162; i163 = 163; i164 = 164; i165 = 165;
    i166 = 166; i167 = 167; i168 = 168; i169 = 169; i170 = 170; i171 = 171;
    i172 = 172; i173 = 173; i174 = 174; i175 = 175; i176 = 176; i177 = 177;
    i178 = 178; i179 = 179; i180 = 180; i181 = 181; i182 = 182; i183 = 183;
    i184 = 184; i185 = 185; i186 = 186; i187 = 187; i188 = 188; i189 = 189;
    i190 = 190; i191 = 191; i192 = 192; i193 = 193; i194 = 194; i195 = 195;
    i196 = 196; i197 = 197; i198 = 198; i199 = 199; i200 = 200; i201 = 201;
    i202 = 202; i203 = 203; i204 = 204; i205 = 205; i206 = 206; i207 = 207;
    i208 = 208; i209 = 209; i210 = 210; i211 = 211; i212 = 212; i213 = 213;
    i214 = 214; i215 = 215; i216 = 216; i217 = 217; i218 = 218; i219 = 219;
    i220 = 220; i221 = 221; i222 = 222; i223 = 223; i224 = 224; i225 = 225;
    i226 = 226; i227 = 227; i228 = 228; i229 = 229; i230 = 230; i231 = 231;
    i232 = 232; i233 = 233; i234 = 234; i235 = 235; i236 = 236; i237 = 237;
    i238 = 238; i239 = 239; i240 = 240; i241 = 241; i242 = 242; i243 = 243;
    i244 = 244; i245 = 245; i246 = 246; i247 = 247; i248 = 248; i249 = 249;
    i250 = 250; i251 = 251; i252 = 252; i253 = 253; i254 = 254; i255 = 255;
  }

let inlined_toplevel =
  match inlined with
  | Inlined r -> Inlined { r with i0 = 1000; i255 = 2000 }
  | Other _ -> assert false

let () =
  match inlined_toplevel, inlined with
  | Inlined r', Inlined r ->
    Printf.printf "inlined, toplevel: i0=%d i1=%d i255=%d (original: i0=%d)\n"
      r'.i0 r'.i1 r'.i255 r.i0
  | _ -> assert false

let[@inline never] inlined_after_read t x =
  match t with
  | Inlined r ->
    let old_i0 = r.i0 in
    (match Inlined { r with i0 = x } with
    | Inlined r' as t' -> old_i0, r'.i0, t'
    | Other _ -> assert false)
  | Other _ -> assert false

let () =
  match inlined_after_read inlined 1001 with
  | old_i0, i0, Inlined r ->
    Printf.printf
      "inlined, after read: i0=%d (old: i0=%d) (from caller: i0=%d)\n" i0
      old_i0 r.i0
  | _ -> assert false

(* Inlined records of extension constructors *)

type extensible = ..

type extensible +=
  | Extension of {
      e0 : int; e1 : int; e2 : int; e3 : int; e4 : int; e5 : int; e6 : int;
      e7 : int; e8 : int; e9 : int; e10 : int; e11 : int; e12 : int; e13 : int;
      e14 : int; e15 : int; e16 : int; e17 : int; e18 : int; e19 : int;
      e20 : int; e21 : int; e22 : int; e23 : int; e24 : int; e25 : int;
      e26 : int; e27 : int; e28 : int; e29 : int; e30 : int; e31 : int;
      e32 : int; e33 : int; e34 : int; e35 : int; e36 : int; e37 : int;
      e38 : int; e39 : int; e40 : int; e41 : int; e42 : int; e43 : int;
      e44 : int; e45 : int; e46 : int; e47 : int; e48 : int; e49 : int;
      e50 : int; e51 : int; e52 : int; e53 : int; e54 : int; e55 : int;
      e56 : int; e57 : int; e58 : int; e59 : int; e60 : int; e61 : int;
      e62 : int; e63 : int; e64 : int; e65 : int; e66 : int; e67 : int;
      e68 : int; e69 : int; e70 : int; e71 : int; e72 : int; e73 : int;
      e74 : int; e75 : int; e76 : int; e77 : int; e78 : int; e79 : int;
      e80 : int; e81 : int; e82 : int; e83 : int; e84 : int; e85 : int;
      e86 : int; e87 : int; e88 : int; e89 : int; e90 : int; e91 : int;
      e92 : int; e93 : int; e94 : int; e95 : int; e96 : int; e97 : int;
      e98 : int; e99 : int; e100 : int; e101 : int; e102 : int; e103 : int;
      e104 : int; e105 : int; e106 : int; e107 : int; e108 : int; e109 : int;
      e110 : int; e111 : int; e112 : int; e113 : int; e114 : int; e115 : int;
      e116 : int; e117 : int; e118 : int; e119 : int; e120 : int; e121 : int;
      e122 : int; e123 : int; e124 : int; e125 : int; e126 : int; e127 : int;
      e128 : int; e129 : int; e130 : int; e131 : int; e132 : int; e133 : int;
      e134 : int; e135 : int; e136 : int; e137 : int; e138 : int; e139 : int;
      e140 : int; e141 : int; e142 : int; e143 : int; e144 : int; e145 : int;
      e146 : int; e147 : int; e148 : int; e149 : int; e150 : int; e151 : int;
      e152 : int; e153 : int; e154 : int; e155 : int; e156 : int; e157 : int;
      e158 : int; e159 : int; e160 : int; e161 : int; e162 : int; e163 : int;
      e164 : int; e165 : int; e166 : int; e167 : int; e168 : int; e169 : int;
      e170 : int; e171 : int; e172 : int; e173 : int; e174 : int; e175 : int;
      e176 : int; e177 : int; e178 : int; e179 : int; e180 : int; e181 : int;
      e182 : int; e183 : int; e184 : int; e185 : int; e186 : int; e187 : int;
      e188 : int; e189 : int; e190 : int; e191 : int; e192 : int; e193 : int;
      e194 : int; e195 : int; e196 : int; e197 : int; e198 : int; e199 : int;
      e200 : int; e201 : int; e202 : int; e203 : int; e204 : int; e205 : int;
      e206 : int; e207 : int; e208 : int; e209 : int; e210 : int; e211 : int;
      e212 : int; e213 : int; e214 : int; e215 : int; e216 : int; e217 : int;
      e218 : int; e219 : int; e220 : int; e221 : int; e222 : int; e223 : int;
      e224 : int; e225 : int; e226 : int; e227 : int; e228 : int; e229 : int;
      e230 : int; e231 : int; e232 : int; e233 : int; e234 : int; e235 : int;
      e236 : int; e237 : int; e238 : int; e239 : int; e240 : int; e241 : int;
      e242 : int; e243 : int; e244 : int; e245 : int; e246 : int; e247 : int;
      e248 : int; e249 : int; e250 : int; e251 : int; e252 : int; e253 : int;
      e254 : int; e255 : int;
    }

let extension =
  Extension {
    e0 = 0; e1 = 1; e2 = 2; e3 = 3; e4 = 4; e5 = 5; e6 = 6; e7 = 7; e8 = 8;
    e9 = 9; e10 = 10; e11 = 11; e12 = 12; e13 = 13; e14 = 14; e15 = 15;
    e16 = 16; e17 = 17; e18 = 18; e19 = 19; e20 = 20; e21 = 21; e22 = 22;
    e23 = 23; e24 = 24; e25 = 25; e26 = 26; e27 = 27; e28 = 28; e29 = 29;
    e30 = 30; e31 = 31; e32 = 32; e33 = 33; e34 = 34; e35 = 35; e36 = 36;
    e37 = 37; e38 = 38; e39 = 39; e40 = 40; e41 = 41; e42 = 42; e43 = 43;
    e44 = 44; e45 = 45; e46 = 46; e47 = 47; e48 = 48; e49 = 49; e50 = 50;
    e51 = 51; e52 = 52; e53 = 53; e54 = 54; e55 = 55; e56 = 56; e57 = 57;
    e58 = 58; e59 = 59; e60 = 60; e61 = 61; e62 = 62; e63 = 63; e64 = 64;
    e65 = 65; e66 = 66; e67 = 67; e68 = 68; e69 = 69; e70 = 70; e71 = 71;
    e72 = 72; e73 = 73; e74 = 74; e75 = 75; e76 = 76; e77 = 77; e78 = 78;
    e79 = 79; e80 = 80; e81 = 81; e82 = 82; e83 = 83; e84 = 84; e85 = 85;
    e86 = 86; e87 = 87; e88 = 88; e89 = 89; e90 = 90; e91 = 91; e92 = 92;
    e93 = 93; e94 = 94; e95 = 95; e96 = 96; e97 = 97; e98 = 98; e99 = 99;
    e100 = 100; e101 = 101; e102 = 102; e103 = 103; e104 = 104; e105 = 105;
    e106 = 106; e107 = 107; e108 = 108; e109 = 109; e110 = 110; e111 = 111;
    e112 = 112; e113 = 113; e114 = 114; e115 = 115; e116 = 116; e117 = 117;
    e118 = 118; e119 = 119; e120 = 120; e121 = 121; e122 = 122; e123 = 123;
    e124 = 124; e125 = 125; e126 = 126; e127 = 127; e128 = 128; e129 = 129;
    e130 = 130; e131 = 131; e132 = 132; e133 = 133; e134 = 134; e135 = 135;
    e136 = 136; e137 = 137; e138 = 138; e139 = 139; e140 = 140; e141 = 141;
    e142 = 142; e143 = 143; e144 = 144; e145 = 145; e146 = 146; e147 = 147;
    e148 = 148; e149 = 149; e150 = 150; e151 = 151; e152 = 152; e153 = 153;
    e154 = 154; e155 = 155; e156 = 156; e157 = 157; e158 = 158; e159 = 159;
    e160 = 160; e161 = 161; e162 = 162; e163 = 163; e164 = 164; e165 = 165;
    e166 = 166; e167 = 167; e168 = 168; e169 = 169; e170 = 170; e171 = 171;
    e172 = 172; e173 = 173; e174 = 174; e175 = 175; e176 = 176; e177 = 177;
    e178 = 178; e179 = 179; e180 = 180; e181 = 181; e182 = 182; e183 = 183;
    e184 = 184; e185 = 185; e186 = 186; e187 = 187; e188 = 188; e189 = 189;
    e190 = 190; e191 = 191; e192 = 192; e193 = 193; e194 = 194; e195 = 195;
    e196 = 196; e197 = 197; e198 = 198; e199 = 199; e200 = 200; e201 = 201;
    e202 = 202; e203 = 203; e204 = 204; e205 = 205; e206 = 206; e207 = 207;
    e208 = 208; e209 = 209; e210 = 210; e211 = 211; e212 = 212; e213 = 213;
    e214 = 214; e215 = 215; e216 = 216; e217 = 217; e218 = 218; e219 = 219;
    e220 = 220; e221 = 221; e222 = 222; e223 = 223; e224 = 224; e225 = 225;
    e226 = 226; e227 = 227; e228 = 228; e229 = 229; e230 = 230; e231 = 231;
    e232 = 232; e233 = 233; e234 = 234; e235 = 235; e236 = 236; e237 = 237;
    e238 = 238; e239 = 239; e240 = 240; e241 = 241; e242 = 242; e243 = 243;
    e244 = 244; e245 = 245; e246 = 246; e247 = 247; e248 = 248; e249 = 249;
    e250 = 250; e251 = 251; e252 = 252; e253 = 253; e254 = 254; e255 = 255;
  }

let extension_toplevel =
  match extension with
  | Extension r -> Extension { r with e0 = 1000; e255 = 2000 }
  | _ -> assert false

let () =
  match extension_toplevel, extension with
  | Extension r', Extension r ->
    Printf.printf "extension, toplevel: e0=%d e1=%d e255=%d (original: e0=%d)\n"
      r'.e0 r'.e1 r'.e255 r.e0
  | _ -> assert false

let[@inline never] extension_after_read t x =
  match t with
  | Extension r ->
    let old_e0 = r.e0 in
    (match Extension { r with e0 = x } with
    | Extension r' as t' -> old_e0, r'.e0, t'
    | _ -> assert false)
  | _ -> assert false

let () =
  match extension_after_read extension 1001 with
  | old_e0, e0, Extension r ->
    Printf.printf
      "extension, after read: e0=%d (old: e0=%d) (from caller: e0=%d)\n" e0
      old_e0 r.e0
  | _ -> assert false

(* An update that changes the type of a field that has been read from the
   original *)

let[@inline never] boxed_change_of_type (r : string boxed) =
  let length = String.length r.a255 in
  let r' = { r with a255 = length } in
  r'.a255 + 1, r'

let () =
  let n, r = boxed_change_of_type boxed in
  Printf.printf "boxed, change of type: a255+1=%d (from caller: a255=%d)\n" n
    r.a255
