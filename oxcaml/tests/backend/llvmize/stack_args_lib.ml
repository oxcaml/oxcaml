(* Native functions with 100 parameters, which collect while the arguments
   passed on the stack are live. *)
let[@inline never] [@local never] cat_strings s0 s1 s2 s3 s4 s5 s6 s7 s8 s9 s10
    s11 s12 s13 s14 s15 s16 s17 s18 s19 s20 s21 s22 s23 s24 s25 s26 s27 s28 s29
    s30 s31 s32 s33 s34 s35 s36 s37 s38 s39 s40 s41 s42 s43 s44 s45 s46 s47 s48
    s49 s50 s51 s52 s53 s54 s55 s56 s57 s58 s59 s60 s61 s62 s63 s64 s65 s66 s67
    s68 s69 s70 s71 s72 s73 s74 s75 s76 s77 s78 s79 s80 s81 s82 s83 s84 s85 s86
    s87 s88 s89 s90 s91 s92 s93 s94 s95 s96 s97 s98 s99 =
  Gc.full_major ();
  String.concat ","
    [ s0;
      s1;
      s2;
      s3;
      s4;
      s5;
      s6;
      s7;
      s8;
      s9;
      s10;
      s11;
      s12;
      s13;
      s14;
      s15;
      s16;
      s17;
      s18;
      s19;
      s20;
      s21;
      s22;
      s23;
      s24;
      s25;
      s26;
      s27;
      s28;
      s29;
      s30;
      s31;
      s32;
      s33;
      s34;
      s35;
      s36;
      s37;
      s38;
      s39;
      s40;
      s41;
      s42;
      s43;
      s44;
      s45;
      s46;
      s47;
      s48;
      s49;
      s50;
      s51;
      s52;
      s53;
      s54;
      s55;
      s56;
      s57;
      s58;
      s59;
      s60;
      s61;
      s62;
      s63;
      s64;
      s65;
      s66;
      s67;
      s68;
      s69;
      s70;
      s71;
      s72;
      s73;
      s74;
      s75;
      s76;
      s77;
      s78;
      s79;
      s80;
      s81;
      s82;
      s83;
      s84;
      s85;
      s86;
      s87;
      s88;
      s89;
      s90;
      s91;
      s92;
      s93;
      s94;
      s95;
      s96;
      s97;
      s98;
      s99 ]

let[@inline never] [@local never] weigh_floats y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10
    y11 y12 y13 y14 y15 y16 y17 y18 y19 y20 y21 y22 y23 y24 y25 y26 y27 y28 y29
    y30 y31 y32 y33 y34 y35 y36 y37 y38 y39 y40 y41 y42 y43 y44 y45 y46 y47 y48
    y49 y50 y51 y52 y53 y54 y55 y56 y57 y58 y59 y60 y61 y62 y63 y64 y65 y66 y67
    y68 y69 y70 y71 y72 y73 y74 y75 y76 y77 y78 y79 y80 y81 y82 y83 y84 y85 y86
    y87 y88 y89 y90 y91 y92 y93 y94 y95 y96 y97 y98 y99 =
  (1. *. y0) +. (2. *. y1) +. (3. *. y2) +. (4. *. y3) +. (5. *. y4)
  +. (6. *. y5) +. (7. *. y6) +. (8. *. y7) +. (9. *. y8) +. (10. *. y9)
  +. (11. *. y10) +. (12. *. y11) +. (13. *. y12) +. (14. *. y13)
  +. (15. *. y14) +. (16. *. y15) +. (17. *. y16) +. (18. *. y17)
  +. (19. *. y18) +. (20. *. y19) +. (21. *. y20) +. (22. *. y21)
  +. (23. *. y22) +. (24. *. y23) +. (25. *. y24) +. (26. *. y25)
  +. (27. *. y26) +. (28. *. y27) +. (29. *. y28) +. (30. *. y29)
  +. (31. *. y30) +. (32. *. y31) +. (33. *. y32) +. (34. *. y33)
  +. (35. *. y34) +. (36. *. y35) +. (37. *. y36) +. (38. *. y37)
  +. (39. *. y38) +. (40. *. y39) +. (41. *. y40) +. (42. *. y41)
  +. (43. *. y42) +. (44. *. y43) +. (45. *. y44) +. (46. *. y45)
  +. (47. *. y46) +. (48. *. y47) +. (49. *. y48) +. (50. *. y49)
  +. (51. *. y50) +. (52. *. y51) +. (53. *. y52) +. (54. *. y53)
  +. (55. *. y54) +. (56. *. y55) +. (57. *. y56) +. (58. *. y57)
  +. (59. *. y58) +. (60. *. y59) +. (61. *. y60) +. (62. *. y61)
  +. (63. *. y62) +. (64. *. y63) +. (65. *. y64) +. (66. *. y65)
  +. (67. *. y66) +. (68. *. y67) +. (69. *. y68) +. (70. *. y69)
  +. (71. *. y70) +. (72. *. y71) +. (73. *. y72) +. (74. *. y73)
  +. (75. *. y74) +. (76. *. y75) +. (77. *. y76) +. (78. *. y77)
  +. (79. *. y78) +. (80. *. y79) +. (81. *. y80) +. (82. *. y81)
  +. (83. *. y82) +. (84. *. y83) +. (85. *. y84) +. (86. *. y85)
  +. (87. *. y86) +. (88. *. y87) +. (89. *. y88) +. (90. *. y89)
  +. (91. *. y90) +. (92. *. y91) +. (93. *. y92) +. (94. *. y93)
  +. (95. *. y94) +. (96. *. y95) +. (97. *. y96) +. (98. *. y97)
  +. (99. *. y98) +. (100. *. y99)

let[@inline never] [@local never] mixed (s0 : string) (y0 : float) (s1 : string)
    (y1 : float) (s2 : string) (y2 : float) (s3 : string) (y3 : float)
    (s4 : string) (y4 : float) (s5 : string) (y5 : float) (s6 : string)
    (y6 : float) (s7 : string) (y7 : float) (s8 : string) (y8 : float)
    (s9 : string) (y9 : float) (s10 : string) (y10 : float) (s11 : string)
    (y11 : float) (s12 : string) (y12 : float) (s13 : string) (y13 : float)
    (s14 : string) (y14 : float) (s15 : string) (y15 : float) (s16 : string)
    (y16 : float) (s17 : string) (y17 : float) (s18 : string) (y18 : float)
    (s19 : string) (y19 : float) (s20 : string) (y20 : float) (s21 : string)
    (y21 : float) (s22 : string) (y22 : float) (s23 : string) (y23 : float)
    (s24 : string) (y24 : float) (s25 : string) (y25 : float) (s26 : string)
    (y26 : float) (s27 : string) (y27 : float) (s28 : string) (y28 : float)
    (s29 : string) (y29 : float) (s30 : string) (y30 : float) (s31 : string)
    (y31 : float) (s32 : string) (y32 : float) (s33 : string) (y33 : float)
    (s34 : string) (y34 : float) (s35 : string) (y35 : float) (s36 : string)
    (y36 : float) (s37 : string) (y37 : float) (s38 : string) (y38 : float)
    (s39 : string) (y39 : float) (s40 : string) (y40 : float) (s41 : string)
    (y41 : float) (s42 : string) (y42 : float) (s43 : string) (y43 : float)
    (s44 : string) (y44 : float) (s45 : string) (y45 : float) (s46 : string)
    (y46 : float) (s47 : string) (y47 : float) (s48 : string) (y48 : float)
    (s49 : string) (y49 : float) =
  Gc.compact ();
  String.concat ","
    [ s0 ^ string_of_float y0;
      s1 ^ string_of_float y1;
      s2 ^ string_of_float y2;
      s3 ^ string_of_float y3;
      s4 ^ string_of_float y4;
      s5 ^ string_of_float y5;
      s6 ^ string_of_float y6;
      s7 ^ string_of_float y7;
      s8 ^ string_of_float y8;
      s9 ^ string_of_float y9;
      s10 ^ string_of_float y10;
      s11 ^ string_of_float y11;
      s12 ^ string_of_float y12;
      s13 ^ string_of_float y13;
      s14 ^ string_of_float y14;
      s15 ^ string_of_float y15;
      s16 ^ string_of_float y16;
      s17 ^ string_of_float y17;
      s18 ^ string_of_float y18;
      s19 ^ string_of_float y19;
      s20 ^ string_of_float y20;
      s21 ^ string_of_float y21;
      s22 ^ string_of_float y22;
      s23 ^ string_of_float y23;
      s24 ^ string_of_float y24;
      s25 ^ string_of_float y25;
      s26 ^ string_of_float y26;
      s27 ^ string_of_float y27;
      s28 ^ string_of_float y28;
      s29 ^ string_of_float y29;
      s30 ^ string_of_float y30;
      s31 ^ string_of_float y31;
      s32 ^ string_of_float y32;
      s33 ^ string_of_float y33;
      s34 ^ string_of_float y34;
      s35 ^ string_of_float y35;
      s36 ^ string_of_float y36;
      s37 ^ string_of_float y37;
      s38 ^ string_of_float y38;
      s39 ^ string_of_float y39;
      s40 ^ string_of_float y40;
      s41 ^ string_of_float y41;
      s42 ^ string_of_float y42;
      s43 ^ string_of_float y43;
      s44 ^ string_of_float y44;
      s45 ^ string_of_float y45;
      s46 ^ string_of_float y46;
      s47 ^ string_of_float y47;
      s48 ^ string_of_float y48;
      s49 ^ string_of_float y49 ]

module Floats = struct
  (* A native function with 100 unboxed float parameters: those beyond the
     registers and the domain state are passed on the stack. *)
  external box : float# -> float = "%box_float"
  let[@inline never] [@local never] pick (y0 : float#) (y1 : float#) (y2 : float#) (y3 : float#) (y4 : float#) (y5 : float#) (y6 : float#) (y7 : float#) (y8 : float#) (y9 : float#) (y10 : float#) (y11 : float#) (y12 : float#) (y13 : float#) (y14 : float#) (y15 : float#) (y16 : float#) (y17 : float#) (y18 : float#) (y19 : float#) (y20 : float#) (y21 : float#) (y22 : float#) (y23 : float#) (y24 : float#) (y25 : float#) (y26 : float#) (y27 : float#) (y28 : float#) (y29 : float#) (y30 : float#) (y31 : float#) (y32 : float#) (y33 : float#) (y34 : float#) (y35 : float#) (y36 : float#) (y37 : float#) (y38 : float#) (y39 : float#) (y40 : float#) (y41 : float#) (y42 : float#) (y43 : float#) (y44 : float#) (y45 : float#) (y46 : float#) (y47 : float#) (y48 : float#) (y49 : float#) (y50 : float#) (y51 : float#) (y52 : float#) (y53 : float#) (y54 : float#) (y55 : float#) (y56 : float#) (y57 : float#) (y58 : float#) (y59 : float#) (y60 : float#) (y61 : float#) (y62 : float#) (y63 : float#) (y64 : float#) (y65 : float#) (y66 : float#) (y67 : float#) (y68 : float#) (y69 : float#) (y70 : float#) (y71 : float#) (y72 : float#) (y73 : float#) (y74 : float#) (y75 : float#) (y76 : float#) (y77 : float#) (y78 : float#) (y79 : float#) (y80 : float#) (y81 : float#) (y82 : float#) (y83 : float#) (y84 : float#) (y85 : float#) (y86 : float#) (y87 : float#) (y88 : float#) (y89 : float#) (y90 : float#) (y91 : float#) (y92 : float#) (y93 : float#) (y94 : float#) (y95 : float#) (y96 : float#) (y97 : float#) (y98 : float#) (y99 : float#) =
    Gc.full_major ();
    String.concat " " (List.map string_of_float [box y0; box y1; box y2; box y3; box y4; box y5; box y6; box y7; box y8; box y9; box y10; box y11; box y12; box y13; box y14; box y15; box y16; box y17; box y18; box y19; box y20; box y21; box y22; box y23; box y24; box y25; box y26; box y27; box y28; box y29; box y30; box y31; box y32; box y33; box y34; box y35; box y36; box y37; box y38; box y39; box y40; box y41; box y42; box y43; box y44; box y45; box y46; box y47; box y48; box y49; box y50; box y51; box y52; box y53; box y54; box y55; box y56; box y57; box y58; box y59; box y60; box y61; box y62; box y63; box y64; box y65; box y66; box y67; box y68; box y69; box y70; box y71; box y72; box y73; box y74; box y75; box y76; box y77; box y78; box y79; box y80; box y81; box y82; box y83; box y84; box y85; box y86; box y87; box y88; box y89; box y90; box y91; box y92; box y93; box y94; box y95; box y96; box y97; box y98; box y99])
end
