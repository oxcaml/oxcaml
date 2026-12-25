(* Arguments and parameters beyond the registers and the domain state, which are
   passed on the stack *)

module Many_params = struct
  (* Functions with more parameters than registers and domain state slots, so that
     some are passed on the stack. *)

  let[@inline never] [@local never] sum_ints x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11
      x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30
      x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49
      x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 x64 x65 x66 x67 x68
      x69 x70 x71 x72 x73 x74 x75 x76 x77 x78 x79 x80 x81 x82 x83 x84 x85 x86 x87
      x88 x89 x90 x91 x92 x93 x94 x95 x96 x97 x98 x99 =
    (1 * x0) + (2 * x1) + (3 * x2) + (4 * x3) + (5 * x4) + (6 * x5) + (7 * x6)
    + (8 * x7) + (9 * x8) + (10 * x9) + (11 * x10) + (12 * x11) + (13 * x12)
    + (14 * x13) + (15 * x14) + (16 * x15) + (17 * x16) + (18 * x17) + (19 * x18)
    + (20 * x19) + (21 * x20) + (22 * x21) + (23 * x22) + (24 * x23) + (25 * x24)
    + (26 * x25) + (27 * x26) + (28 * x27) + (29 * x28) + (30 * x29) + (31 * x30)
    + (32 * x31) + (33 * x32) + (34 * x33) + (35 * x34) + (36 * x35) + (37 * x36)
    + (38 * x37) + (39 * x38) + (40 * x39) + (41 * x40) + (42 * x41) + (43 * x42)
    + (44 * x43) + (45 * x44) + (46 * x45) + (47 * x46) + (48 * x47) + (49 * x48)
    + (50 * x49) + (51 * x50) + (52 * x51) + (53 * x52) + (54 * x53) + (55 * x54)
    + (56 * x55) + (57 * x56) + (58 * x57) + (59 * x58) + (60 * x59) + (61 * x60)
    + (62 * x61) + (63 * x62) + (64 * x63) + (65 * x64) + (66 * x65) + (67 * x66)
    + (68 * x67) + (69 * x68) + (70 * x69) + (71 * x70) + (72 * x71) + (73 * x72)
    + (74 * x73) + (75 * x74) + (76 * x75) + (77 * x76) + (78 * x77) + (79 * x78)
    + (80 * x79) + (81 * x80) + (82 * x81) + (83 * x82) + (84 * x83) + (85 * x84)
    + (86 * x85) + (87 * x86) + (88 * x87) + (89 * x88) + (90 * x89) + (91 * x90)
    + (92 * x91) + (93 * x92) + (94 * x93) + (95 * x94) + (96 * x95) + (97 * x96)
    + (98 * x97) + (99 * x98) + (100 * x99)

  let[@inline never] [@local never] sum_floats y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10
      y11 y12 y13 y14 y15 y16 y17 y18 y19 y20 y21 y22 y23 y24 y25 y26 y27 y28 y29
      y30 y31 y32 y33 y34 y35 y36 y37 y38 y39 y40 y41 y42 y43 y44 y45 y46 y47 y48
      y49 y50 y51 y52 y53 y54 y55 y56 y57 y58 y59 y60 y61 y62 y63 y64 y65 y66 y67
      y68 y69 y70 y71 y72 y73 y74 y75 y76 y77 y78 y79 y80 y81 y82 y83 y84 y85 y86
      y87 y88 y89 y90 y91 y92 y93 y94 y95 y96 y97 y98 y99 =
    y0 +. y1 +. y2 +. y3 +. y4 +. y5 +. y6 +. y7 +. y8 +. y9 +. y10 +. y11 +. y12
    +. y13 +. y14 +. y15 +. y16 +. y17 +. y18 +. y19 +. y20 +. y21 +. y22 +. y23
    +. y24 +. y25 +. y26 +. y27 +. y28 +. y29 +. y30 +. y31 +. y32 +. y33 +. y34
    +. y35 +. y36 +. y37 +. y38 +. y39 +. y40 +. y41 +. y42 +. y43 +. y44 +. y45
    +. y46 +. y47 +. y48 +. y49 +. y50 +. y51 +. y52 +. y53 +. y54 +. y55 +. y56
    +. y57 +. y58 +. y59 +. y60 +. y61 +. y62 +. y63 +. y64 +. y65 +. y66 +. y67
    +. y68 +. y69 +. y70 +. y71 +. y72 +. y73 +. y74 +. y75 +. y76 +. y77 +. y78
    +. y79 +. y80 +. y81 +. y82 +. y83 +. y84 +. y85 +. y86 +. y87 +. y88 +. y89
    +. y90 +. y91 +. y92 +. y93 +. y94 +. y95 +. y96 +. y97 +. y98 +. y99
end

module Native_callees = struct
  (* Calls with arguments on the stack, around which the stack pointer must not
     move: the frame descriptors give the size of the frame. *)
  open Stack_args_lib

  let run () =
    print_endline
      (cat_strings (string_of_int 0) (string_of_int 1) (string_of_int 2)
         (string_of_int 3) (string_of_int 4) (string_of_int 5) (string_of_int 6)
         (string_of_int 7) (string_of_int 8) (string_of_int 9) (string_of_int 10)
         (string_of_int 11) (string_of_int 12) (string_of_int 13)
         (string_of_int 14) (string_of_int 15) (string_of_int 16)
         (string_of_int 17) (string_of_int 18) (string_of_int 19)
         (string_of_int 20) (string_of_int 21) (string_of_int 22)
         (string_of_int 23) (string_of_int 24) (string_of_int 25)
         (string_of_int 26) (string_of_int 27) (string_of_int 28)
         (string_of_int 29) (string_of_int 30) (string_of_int 31)
         (string_of_int 32) (string_of_int 33) (string_of_int 34)
         (string_of_int 35) (string_of_int 36) (string_of_int 37)
         (string_of_int 38) (string_of_int 39) (string_of_int 40)
         (string_of_int 41) (string_of_int 42) (string_of_int 43)
         (string_of_int 44) (string_of_int 45) (string_of_int 46)
         (string_of_int 47) (string_of_int 48) (string_of_int 49)
         (string_of_int 50) (string_of_int 51) (string_of_int 52)
         (string_of_int 53) (string_of_int 54) (string_of_int 55)
         (string_of_int 56) (string_of_int 57) (string_of_int 58)
         (string_of_int 59) (string_of_int 60) (string_of_int 61)
         (string_of_int 62) (string_of_int 63) (string_of_int 64)
         (string_of_int 65) (string_of_int 66) (string_of_int 67)
         (string_of_int 68) (string_of_int 69) (string_of_int 70)
         (string_of_int 71) (string_of_int 72) (string_of_int 73)
         (string_of_int 74) (string_of_int 75) (string_of_int 76)
         (string_of_int 77) (string_of_int 78) (string_of_int 79)
         (string_of_int 80) (string_of_int 81) (string_of_int 82)
         (string_of_int 83) (string_of_int 84) (string_of_int 85)
         (string_of_int 86) (string_of_int 87) (string_of_int 88)
         (string_of_int 89) (string_of_int 90) (string_of_int 91)
         (string_of_int 92) (string_of_int 93) (string_of_int 94)
         (string_of_int 95) (string_of_int 96) (string_of_int 97)
         (string_of_int 98) (string_of_int 99));
    Printf.printf "%.1f\n"
      (weigh_floats 0. 1. 2. 3. 4. 5. 6. 7. 8. 9. 10. 11. 12. 13. 14. 15. 16. 17.
         18. 19. 20. 21. 22. 23. 24. 25. 26. 27. 28. 29. 30. 31. 32. 33. 34. 35.
         36. 37. 38. 39. 40. 41. 42. 43. 44. 45. 46. 47. 48. 49. 50. 51. 52. 53.
         54. 55. 56. 57. 58. 59. 60. 61. 62. 63. 64. 65. 66. 67. 68. 69. 70. 71.
         72. 73. 74. 75. 76. 77. 78. 79. 80. 81. 82. 83. 84. 85. 86. 87. 88. 89.
         90. 91. 92. 93. 94. 95. 96. 97. 98. 99.);
    print_endline
      (mixed (string_of_int 0) 0.5 (string_of_int 1) 1.5 (string_of_int 2) 2.5
         (string_of_int 3) 3.5 (string_of_int 4) 4.5 (string_of_int 5) 5.5
         (string_of_int 6) 6.5 (string_of_int 7) 7.5 (string_of_int 8) 8.5
         (string_of_int 9) 9.5 (string_of_int 10) 10.5 (string_of_int 11) 11.5
         (string_of_int 12) 12.5 (string_of_int 13) 13.5 (string_of_int 14) 14.5
         (string_of_int 15) 15.5 (string_of_int 16) 16.5 (string_of_int 17) 17.5
         (string_of_int 18) 18.5 (string_of_int 19) 19.5 (string_of_int 20) 20.5
         (string_of_int 21) 21.5 (string_of_int 22) 22.5 (string_of_int 23) 23.5
         (string_of_int 24) 24.5 (string_of_int 25) 25.5 (string_of_int 26) 26.5
         (string_of_int 27) 27.5 (string_of_int 28) 28.5 (string_of_int 29) 29.5
         (string_of_int 30) 30.5 (string_of_int 31) 31.5 (string_of_int 32) 32.5
         (string_of_int 33) 33.5 (string_of_int 34) 34.5 (string_of_int 35) 35.5
         (string_of_int 36) 36.5 (string_of_int 37) 37.5 (string_of_int 38) 38.5
         (string_of_int 39) 39.5 (string_of_int 40) 40.5 (string_of_int 41) 41.5
         (string_of_int 42) 42.5 (string_of_int 43) 43.5 (string_of_int 44) 44.5
         (string_of_int 45) 45.5 (string_of_int 46) 46.5 (string_of_int 47) 47.5
         (string_of_int 48) 48.5 (string_of_int 49) 49.5);
    let f = Sys.opaque_identity cat_strings in
    print_endline
      (f (string_of_int 0) (string_of_int 1) (string_of_int 2) (string_of_int 3)
         (string_of_int 4) (string_of_int 5) (string_of_int 6) (string_of_int 7)
         (string_of_int 8) (string_of_int 9) (string_of_int 10) (string_of_int 11)
         (string_of_int 12) (string_of_int 13) (string_of_int 14)
         (string_of_int 15) (string_of_int 16) (string_of_int 17)
         (string_of_int 18) (string_of_int 19) (string_of_int 20)
         (string_of_int 21) (string_of_int 22) (string_of_int 23)
         (string_of_int 24) (string_of_int 25) (string_of_int 26)
         (string_of_int 27) (string_of_int 28) (string_of_int 29)
         (string_of_int 30) (string_of_int 31) (string_of_int 32)
         (string_of_int 33) (string_of_int 34) (string_of_int 35)
         (string_of_int 36) (string_of_int 37) (string_of_int 38)
         (string_of_int 39) (string_of_int 40) (string_of_int 41)
         (string_of_int 42) (string_of_int 43) (string_of_int 44)
         (string_of_int 45) (string_of_int 46) (string_of_int 47)
         (string_of_int 48) (string_of_int 49) (string_of_int 50)
         (string_of_int 51) (string_of_int 52) (string_of_int 53)
         (string_of_int 54) (string_of_int 55) (string_of_int 56)
         (string_of_int 57) (string_of_int 58) (string_of_int 59)
         (string_of_int 60) (string_of_int 61) (string_of_int 62)
         (string_of_int 63) (string_of_int 64) (string_of_int 65)
         (string_of_int 66) (string_of_int 67) (string_of_int 68)
         (string_of_int 69) (string_of_int 70) (string_of_int 71)
         (string_of_int 72) (string_of_int 73) (string_of_int 74)
         (string_of_int 75) (string_of_int 76) (string_of_int 77)
         (string_of_int 78) (string_of_int 79) (string_of_int 80)
         (string_of_int 81) (string_of_int 82) (string_of_int 83)
         (string_of_int 84) (string_of_int 85) (string_of_int 86)
         (string_of_int 87) (string_of_int 88) (string_of_int 89)
         (string_of_int 90) (string_of_int 91) (string_of_int 92)
         (string_of_int 93) (string_of_int 94) (string_of_int 95)
         (string_of_int 96) (string_of_int 97) (string_of_int 98)
         (string_of_int 99));
    let p =
      Sys.opaque_identity
        (mixed (string_of_int 0) 0.5 (string_of_int 1) 1.5 (string_of_int 2) 2.5
           (string_of_int 3) 3.5 (string_of_int 4) 4.5 (string_of_int 5) 5.5
           (string_of_int 6) 6.5 (string_of_int 7) 7.5 (string_of_int 8) 8.5
           (string_of_int 9) 9.5 (string_of_int 10) 10.5 (string_of_int 11) 11.5
           (string_of_int 12) 12.5 (string_of_int 13) 13.5 (string_of_int 14) 14.5
           (string_of_int 15) 15.5 (string_of_int 16) 16.5 (string_of_int 17) 17.5
           (string_of_int 18) 18.5 (string_of_int 19) 19.5 (string_of_int 20) 20.5
           (string_of_int 21) 21.5 (string_of_int 22) 22.5 (string_of_int 23) 23.5
           (string_of_int 24) 24.5 (string_of_int 25) 25.5 (string_of_int 26) 26.5
           (string_of_int 27) 27.5 (string_of_int 28) 28.5 (string_of_int 29) 29.5
           (string_of_int 30) 30.5 (string_of_int 31) 31.5 (string_of_int 32) 32.5
           (string_of_int 33) 33.5 (string_of_int 34) 34.5 (string_of_int 35) 35.5
           (string_of_int 36) 36.5 (string_of_int 37) 37.5 (string_of_int 38) 38.5
           (string_of_int 39) 39.5)
    in
    print_endline
      (p (string_of_int 40) 40.5 (string_of_int 41) 41.5 (string_of_int 42) 42.5
         (string_of_int 43) 43.5 (string_of_int 44) 44.5 (string_of_int 45) 45.5
         (string_of_int 46) 46.5 (string_of_int 47) 47.5 (string_of_int 48) 48.5
         (string_of_int 49) 49.5)
end

module Floats = struct
  (* Native passes floats in XMM0-9 only: LLVM passed the first unboxed floats
     beyond the domain state in XMM10-15 instead of on the stack. *)
  external unbox : float -> float# = "%unbox_float"

  let run () =
  print_endline (Stack_args_lib.Floats.pick (unbox 0.5) (unbox 1.5) (unbox 2.5) (unbox 3.5) (unbox 4.5) (unbox 5.5) (unbox 6.5) (unbox 7.5) (unbox 8.5) (unbox 9.5) (unbox 10.5) (unbox 11.5) (unbox 12.5) (unbox 13.5) (unbox 14.5) (unbox 15.5) (unbox 16.5) (unbox 17.5) (unbox 18.5) (unbox 19.5) (unbox 20.5) (unbox 21.5) (unbox 22.5) (unbox 23.5) (unbox 24.5) (unbox 25.5) (unbox 26.5) (unbox 27.5) (unbox 28.5) (unbox 29.5) (unbox 30.5) (unbox 31.5) (unbox 32.5) (unbox 33.5) (unbox 34.5) (unbox 35.5) (unbox 36.5) (unbox 37.5) (unbox 38.5) (unbox 39.5) (unbox 40.5) (unbox 41.5) (unbox 42.5) (unbox 43.5) (unbox 44.5) (unbox 45.5) (unbox 46.5) (unbox 47.5) (unbox 48.5) (unbox 49.5) (unbox 50.5) (unbox 51.5) (unbox 52.5) (unbox 53.5) (unbox 54.5) (unbox 55.5) (unbox 56.5) (unbox 57.5) (unbox 58.5) (unbox 59.5) (unbox 60.5) (unbox 61.5) (unbox 62.5) (unbox 63.5) (unbox 64.5) (unbox 65.5) (unbox 66.5) (unbox 67.5) (unbox 68.5) (unbox 69.5) (unbox 70.5) (unbox 71.5) (unbox 72.5) (unbox 73.5) (unbox 74.5) (unbox 75.5) (unbox 76.5) (unbox 77.5) (unbox 78.5) (unbox 79.5) (unbox 80.5) (unbox 81.5) (unbox 82.5) (unbox 83.5) (unbox 84.5) (unbox 85.5) (unbox 86.5) (unbox 87.5) (unbox 88.5) (unbox 89.5) (unbox 90.5) (unbox 91.5) (unbox 92.5) (unbox 93.5) (unbox 94.5) (unbox 95.5) (unbox 96.5) (unbox 97.5) (unbox 98.5) (unbox 99.5))
end

module Llvm_callees = struct
  (* LLVM calls of LLVM functions with parameters on the stack. *)
  open Stack_args_llvm_lib

  let[@inline never] [@local never] a () = #{ f0 = string_of_int 100; f1 = 101.25; f2 = 102; f3 = #103.5; f4 = string_of_int 104; f5 = 105.25; f6 = 106; f7 = #107.5; f8 = string_of_int 108; f9 = 109.25; f10 = 110; f11 = #111.5; f12 = string_of_int 112; f13 = 113.25; f14 = 114; f15 = #115.5; f16 = string_of_int 116; f17 = 117.25; f18 = 118; f19 = #119.5; f20 = string_of_int 120; f21 = 121.25; f22 = 122; f23 = #123.5; f24 = string_of_int 124; f25 = 125.25; f26 = 126; f27 = #127.5; f28 = string_of_int 128; f29 = 129.25; f30 = 130; f31 = #131.5; f32 = string_of_int 132; f33 = 133.25; f34 = 134; f35 = #135.5; f36 = string_of_int 136; f37 = 137.25; f38 = 138; f39 = #139.5 }

  let[@inline never] [@local never] b () = #{ f0 = string_of_int 200; f1 = 201.25; f2 = 202; f3 = #203.5; f4 = string_of_int 204; f5 = 205.25; f6 = 206; f7 = #207.5; f8 = string_of_int 208; f9 = 209.25; f10 = 210; f11 = #211.5; f12 = string_of_int 212; f13 = 213.25; f14 = 214; f15 = #215.5; f16 = string_of_int 216; f17 = 217.25; f18 = 218; f19 = #219.5; f20 = string_of_int 220; f21 = 221.25; f22 = 222; f23 = #223.5; f24 = string_of_int 224; f25 = 225.25; f26 = 226; f27 = #227.5; f28 = string_of_int 228; f29 = 229.25; f30 = 230; f31 = #231.5; f32 = string_of_int 232; f33 = 233.25; f34 = 234; f35 = #235.5; f36 = string_of_int 236; f37 = 237.25; f38 = 238; f39 = #239.5 }

  let[@inline never] [@local never] c () = #{ f0 = string_of_int 300; f1 = 301.25; f2 = 302; f3 = #303.5; f4 = string_of_int 304; f5 = 305.25; f6 = 306; f7 = #307.5; f8 = string_of_int 308; f9 = 309.25; f10 = 310; f11 = #311.5; f12 = string_of_int 312; f13 = 313.25; f14 = 314; f15 = #315.5; f16 = string_of_int 316; f17 = 317.25; f18 = 318; f19 = #319.5; f20 = string_of_int 320; f21 = 321.25; f22 = 322; f23 = #323.5; f24 = string_of_int 324; f25 = 325.25; f26 = 326; f27 = #327.5; f28 = string_of_int 328; f29 = 329.25; f30 = 330; f31 = #331.5; f32 = string_of_int 332; f33 = 333.25; f34 = 334; f35 = #335.5; f36 = string_of_int 336; f37 = 337.25; f38 = 338; f39 = #339.5 }

  let run () =
    print_endline (show (a ()) (b ()) (c ()));
    print_endline (forward (a ()) (b ()) (c ()));
    let f = Sys.opaque_identity show in
    print_endline (f (a ()) (b ()) (c ()));
    let p = Sys.opaque_identity (show (a ())) in
    print_endline (p (b ()) (c ()));
    let s i = string_of_int (i + 1000) in
    print_endline (cat_strings (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69) (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    print_endline (tail_from_stack (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69) (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    print_endline (to_fewer (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69) (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    print_endline (rotate 137 (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69) (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    let f = Sys.opaque_identity cat_strings in
    print_endline (f (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69) (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    let p = Sys.opaque_identity (cat_strings (s 0) (s 1) (s 2) (s 3) (s 4) (s 5) (s 6) (s 7) (s 8) (s 9) (s 10) (s 11) (s 12) (s 13) (s 14) (s 15) (s 16) (s 17) (s 18) (s 19) (s 20) (s 21) (s 22) (s 23) (s 24) (s 25) (s 26) (s 27) (s 28) (s 29) (s 30) (s 31) (s 32) (s 33) (s 34) (s 35) (s 36) (s 37) (s 38) (s 39) (s 40) (s 41) (s 42) (s 43) (s 44) (s 45) (s 46) (s 47) (s 48) (s 49) (s 50) (s 51) (s 52) (s 53) (s 54) (s 55) (s 56) (s 57) (s 58) (s 59) (s 60) (s 61) (s 62) (s 63) (s 64) (s 65) (s 66) (s 67) (s 68) (s 69)) in
    print_endline (p (s 70) (s 71) (s 72) (s 73) (s 74) (s 75) (s 76) (s 77) (s 78) (s 79) (s 80) (s 81) (s 82) (s 83) (s 84) (s 85) (s 86) (s 87) (s 88) (s 89) (s 90) (s 91) (s 92) (s 93) (s 94) (s 95) (s 96) (s 97) (s 98) (s 99));
    Printf.printf "%.1f\n" (weigh #{ y0 = 0.; y1 = 1.; y2 = 2.; y3 = 3.; y4 = 4.; y5 = 5.; y6 = 6.; y7 = 7.; y8 = 8.; y9 = 9.; y10 = 10.; y11 = 11.; y12 = 12.; y13 = 13.; y14 = 14.; y15 = 15.; y16 = 16.; y17 = 17.; y18 = 18.; y19 = 19.; y20 = 20.; y21 = 21.; y22 = 22.; y23 = 23.; y24 = 24.; y25 = 25.; y26 = 26.; y27 = 27.; y28 = 28.; y29 = 29.; y30 = 30.; y31 = 31.; y32 = 32.; y33 = 33.; y34 = 34.; y35 = 35.; y36 = 36.; y37 = 37.; y38 = 38.; y39 = 39. } #{ y0 = 40.; y1 = 41.; y2 = 42.; y3 = 43.; y4 = 44.; y5 = 45.; y6 = 46.; y7 = 47.; y8 = 48.; y9 = 49.; y10 = 50.; y11 = 51.; y12 = 52.; y13 = 53.; y14 = 54.; y15 = 55.; y16 = 56.; y17 = 57.; y18 = 58.; y19 = 59.; y20 = 60.; y21 = 61.; y22 = 62.; y23 = 63.; y24 = 64.; y25 = 65.; y26 = 66.; y27 = 67.; y28 = 68.; y29 = 69.; y30 = 70.; y31 = 71.; y32 = 72.; y33 = 73.; y34 = 74.; y35 = 75.; y36 = 76.; y37 = 77.; y38 = 78.; y39 = 79. } #{ y0 = 80.; y1 = 81.; y2 = 82.; y3 = 83.; y4 = 84.; y5 = 85.; y6 = 86.; y7 = 87.; y8 = 88.; y9 = 89.; y10 = 90.; y11 = 91.; y12 = 92.; y13 = 93.; y14 = 94.; y15 = 95.; y16 = 96.; y17 = 97.; y18 = 98.; y19 = 99.; y20 = 100.; y21 = 101.; y22 = 102.; y23 = 103.; y24 = 104.; y25 = 105.; y26 = 106.; y27 = 107.; y28 = 108.; y29 = 109.; y30 = 110.; y31 = 111.; y32 = 112.; y33 = 113.; y34 = 114.; y35 = 115.; y36 = 116.; y37 = 117.; y38 = 118.; y39 = 119. })
end
