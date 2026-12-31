(* TEST
   flags = "-extension-universe alpha -I ${ocamlsrcdir}/utils";
   expect;
 *)

(* Proofs must not be enabled by default, even when enabling alpha extensions,
   since they only make sense in the context of whatever build machinery
   end-users choose to provide to check alleged proofs. That machinery should
   explicitly pass [-extension proofs], and this extension should be enabled
   under no other circumstances. *)

let alpha_enables_proofs = Language_extension.(is_enabled Proofs)
[%%expect{|
val alpha_enables_proofs : bool = false
|}]
