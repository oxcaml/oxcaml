(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/mixed_records.ml (expect test, the
   variant with flags "-extension layouts_alpha"), with -principal, as the
   expect tool also runs it: the items of it that reach code that no other test
   in stage 1 reaches, converted to oxpect. *)

(* A mismatch in [@@flatten_floats] is caught in the representation check*)
module M : sig
  type t = { a : float; b : float#; } [@@flatten_floats]
end = struct
  type t = { a : float; b : float#; }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : float; b : float#; } end
       is not included in
         sig type t = { a : float; b : float#; } end
       Type declarations do not match:
         type t = { a : float; b : float#; }
       is not included in
         type t = { a : float; b : float#; }
       Their internal representations differ:
       the second declaration uses a mixed representation where boxed floats are stored flat.
       File "<phrase_0>", line 1, characters 2-56: Expected declaration
       File "<phrase_0>", line 3, characters 2-37: Actual declaration
|}]

module M : sig
  type t = { a : float; b : float#; }
end = struct
  type t = { a : float; b : float#; } [@@flatten_floats]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : float; b : float#; } end
       is not included in
         sig type t = { a : float; b : float#; } end
       Type declarations do not match:
         type t = { a : float; b : float#; }
       is not included in
         type t = { a : float; b : float#; }
       Their internal representations differ:
       the first declaration uses a mixed representation where boxed floats are stored flat.
       File "<phrase_1>", line 1, characters 2-37: Expected declaration
       File "<phrase_1>", line 3, characters 2-56: Actual declaration
|}]
;;

type bad = A | B [@@flatten_floats]
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The [@@flatten_floats] attribute is only allowed on records with one or more
       non-atomic float fields, one or more float# fields, and all other fields
       void.
|}]

(* There is a cap on the number of fields in the scannable prefix. *)
type ptr = string
type t =
  {
    x1:ptr; x2:ptr; x3:ptr; x4:ptr; x5:ptr; x6:ptr; x7:ptr; x8:ptr;
    x9:ptr; x10:ptr; x11:ptr; x12:ptr; x13:ptr; x14:ptr; x15:ptr; x16:ptr;
    x17:ptr; x18:ptr; x19:ptr; x20:ptr; x21:ptr; x22:ptr; x23:ptr; x24:ptr;
    x25:ptr; x26:ptr; x27:ptr; x28:ptr; x29:ptr; x30:ptr; x31:ptr; x32:ptr;
    x33:ptr; x34:ptr; x35:ptr; x36:ptr; x37:ptr; x38:ptr; x39:ptr; x40:ptr;
    x41:ptr; x42:ptr; x43:ptr; x44:ptr; x45:ptr; x46:ptr; x47:ptr; x48:ptr;
    x49:ptr; x50:ptr; x51:ptr; x52:ptr; x53:ptr; x54:ptr; x55:ptr; x56:ptr;
    x57:ptr; x58:ptr; x59:ptr; x60:ptr; x61:ptr; x62:ptr; x63:ptr; x64:ptr;
    x65:ptr; x66:ptr; x67:ptr; x68:ptr; x69:ptr; x70:ptr; x71:ptr; x72:ptr;
    x73:ptr; x74:ptr; x75:ptr; x76:ptr; x77:ptr; x78:ptr; x79:ptr; x80:ptr;
    x81:ptr; x82:ptr; x83:ptr; x84:ptr; x85:ptr; x86:ptr; x87:ptr; x88:ptr;
    x89:ptr; x90:ptr; x91:ptr; x92:ptr; x93:ptr; x94:ptr; x95:ptr; x96:ptr;
    x97:ptr; x98:ptr; x99:ptr; x100:ptr; x101:ptr; x102:ptr; x103:ptr; x104:ptr;
    x105:ptr; x106:ptr; x107:ptr; x108:ptr; x109:ptr; x110:ptr; x111:ptr; x112:ptr;
    x113:ptr; x114:ptr; x115:ptr; x116:ptr; x117:ptr; x118:ptr; x119:ptr; x120:ptr;
    x121:ptr; x122:ptr; x123:ptr; x124:ptr; x125:ptr; x126:ptr; x127:ptr; x128:ptr;
    x129:ptr; x130:ptr; x131:ptr; x132:ptr; x133:ptr; x134:ptr; x135:ptr; x136:ptr;
    x137:ptr; x138:ptr; x139:ptr; x140:ptr; x141:ptr; x142:ptr; x143:ptr; x144:ptr;
    x145:ptr; x146:ptr; x147:ptr; x148:ptr; x149:ptr; x150:ptr; x151:ptr; x152:ptr;
    x153:ptr; x154:ptr; x155:ptr; x156:ptr; x157:ptr; x158:ptr; x159:ptr; x160:ptr;
    x161:ptr; x162:ptr; x163:ptr; x164:ptr; x165:ptr; x166:ptr; x167:ptr; x168:ptr;
    x169:ptr; x170:ptr; x171:ptr; x172:ptr; x173:ptr; x174:ptr; x175:ptr; x176:ptr;
    x177:ptr; x178:ptr; x179:ptr; x180:ptr; x181:ptr; x182:ptr; x183:ptr; x184:ptr;
    x185:ptr; x186:ptr; x187:ptr; x188:ptr; x189:ptr; x190:ptr; x191:ptr; x192:ptr;
    x193:ptr; x194:ptr; x195:ptr; x196:ptr; x197:ptr; x198:ptr; x199:ptr; x200:ptr;
    x201:ptr; x202:ptr; x203:ptr; x204:ptr; x205:ptr; x206:ptr; x207:ptr; x208:ptr;
    x209:ptr; x210:ptr; x211:ptr; x212:ptr; x213:ptr; x214:ptr; x215:ptr; x216:ptr;
    x217:ptr; x218:ptr; x219:ptr; x220:ptr; x221:ptr; x222:ptr; x223:ptr; x224:ptr;
    x225:ptr; x226:ptr; x227:ptr; x228:ptr; x229:ptr; x230:ptr; x231:ptr; x232:ptr;
    x233:ptr; x234:ptr; x235:ptr; x236:ptr; x237:ptr; x238:ptr; x239:ptr; x240:ptr;
    x241:ptr; x242:ptr; x243:ptr; x244:ptr; x245:ptr; x246:ptr; x247:ptr; x248:ptr;
    x249:ptr; x250:ptr; x251:ptr; x252:ptr; x253:ptr; x254:ptr; x255:ptr;
    unboxed:float#;
  }
[%%expect.error {|
File "_", lines 1-35, characters 0-3:
Error: Mixed records may contain at most 254 value fields prior to the flat suffix, but this one contains 255.
|}]
;;

(* [@@flatten_floats] on all-float record is an error *)
type t = { a : float; b : float } [@@flatten_floats]
[%%expect.error {|
File "_", line 1, characters 0-52:
Error: The [@@flatten_floats] attribute is only allowed on records with one or more
       non-atomic float fields, one or more float# fields, and all other fields
       void.
|}]
;;

(* void accepted *)
type t =
  { a : float#;
    b : float;
    u : unit#;
  } [@@flatten_floats]
;;

(* product of voids not counted as void *)
type bad =
  { a : float#;
    b : float;
    u : #(unit# * unit#);
  } [@@flatten_floats]
[%%expect.error {|
File "_", lines 1-4, characters 0-22:
Error: The [@@flatten_floats] attribute is only allowed on records with one or more
       non-atomic float fields, one or more float# fields, and all other fields
       void.
|}]
