(* TEST
 (* The checks of test.ml with ocamlc.opt rather than ocamlc.byte, without
    those that need ocamlobjinfo: the native-code compiler records coverage
    of the type checker, the bytecode one doesn't. *)
 readonly_files = "\
   bad_alias_of_param.ml bad_alias_of_param.reference \
   bad_arg_impl.ml bad_arg_impl.reference \
   bad_arg_intf.mli bad_arg_intf.reference \
   bad_instance_arg_name_not_found.ml \
     bad_instance_arg_name_not_found.reference \
     bad_instance_arg_name_not_found.no-alias-deps.reference \
   bad_instance_arg_value_not_arg.ml \
     bad_instance_arg_value_not_arg.reference \
     bad_instance_arg_value_not_arg.no-alias-deps.reference \
   bad_instance_arg_value_not_found.ml \
     bad_instance_arg_value_not_found.reference \
     bad_instance_arg_value_not_found.no-alias-deps.reference \
   bad_instance_arg_value_wrong_type.ml \
     bad_instance_arg_value_wrong_type.reference \
     bad_instance_arg_value_wrong_type.no-alias-deps.reference \
   bad_instance_repeated_arg_name.ml bad_instance_repeated_arg_name.reference \
   bad_instance_wrong_mode.ml bad_instance_wrong_mode.reference \
   bad_instantiate_missing_arg.reference \
   bad_instantiate_no_such_param.reference \
   bad_instantiate_not_arg.reference \
   bad_instantiate_not_parameterised.reference \
   bad_instantiate_repeated_param.reference \
   bad_instantiate_wrong_target_name.reference \
   bad_param_param.mli bad_param_param.reference \
   bad_ref_direct.ml bad_ref_direct.reference \
   bad_ref_direct_imported.ml bad_ref_direct_imported.reference \
   bad_ref_indirect.reference \
   category.mli \
   category_b.mli \
   category_b_of_category.ml category_b_of_category.mli \
   category_intf.ml \
   category_of_monoid.ml category_of_monoid.mli \
   category_utils.ml category_utils.mli \
   chain.ml chain.mli \
   float_list_element.ml float_list_element.mli \
   import.ml \
   import_multi_arg.ml \
   int_list_element.ml int_list_element.mli \
   list_element.mli \
   list_monoid.ml list_monoid.mli \
   main.ml main.mli main.reference \
   main_multi_arg.ml main_multi_arg.mli main_multi_arg.reference \
   monoid.mli \
   monoid_of_semigroup.ml monoid_of_semigroup.mli \
   monoid_utils.ml monoid_utils.mli monoid_utils_as_program.reference \
   product_category.ml product_category.mli \
   ref_indirect.ml \
   semigroup.mli \
   string_monoid.ml string_monoid.mli \
   string_semigroup.ml string_semigroup.mli \
   test.reference \
   test_direct_access.ml test_direct_access.reference \
   widget.ml widget.mli \
 ";
 {
   setup-ocamlc.opt-build-env;

   (* CR-someday lmaurer: Remove these when param libs stop spuriously warning *)
   ocamlc_flags = "-w -misplaced-attribute -w -bad-module-name";

   flags = "-as-parameter";
   module = "monoid.mli";
   ocamlc.opt;
   {
     flags = "";
     module = "bad_ref_direct.ml";
     compiler_output2 = "bad_ref_direct.output";
     ocamlc_opt_exit_status = "2";
     ocamlc.opt;

     compiler_reference2 = "bad_ref_direct.reference";
     check-ocamlc.opt-output;
   }{
     flags = "-parameter Monoid";
     module = "bad_alias_of_param.ml";
     compiler_output2 = "bad_alias_of_param.output";
     ocamlc_opt_exit_status = "2";
     ocamlc.opt;

     compiler_reference2 = "bad_alias_of_param.reference";
     check-ocamlc.opt-output;
   }{
     flags = "-parameter Monoid -as-parameter";
     module = "bad_param_param.mli";
     compiler_output2 = "bad_param_param.output";
     ocamlc_opt_exit_status = "2";
     ocamlc.opt;

     compiler_reference2 = "bad_param_param.reference";
     check-ocamlc.opt-output;
   }{
     flags = "-as-argument-for Monoid";
     module = "bad_arg_impl.ml";
     compiler_output2 = "bad_arg_impl.output";
     ocamlc_opt_exit_status = "2";
     ocamlc.opt;

     compiler_reference2 = "bad_arg_impl.reference";
     check-ocamlc.opt-output;
   }{
     flags = "-as-argument-for Monoid";
     module = "bad_arg_intf.mli";
     compiler_output2 = "bad_arg_intf.output";
     ocamlc_opt_exit_status = "2";
     ocamlc.opt;

     compiler_reference2 = "bad_arg_intf.reference";
     check-ocamlc.opt-output;
   }{
     src = "string_monoid.ml";
     dst = "string_monoid_no_mli.ml";
     copy;

     flags = "-as-argument-for Monoid";
     module = "string_monoid_no_mli.ml string_monoid.mli string_monoid.ml";
     ocamlc.opt;

     flags = "";
     module = "test_direct_access.ml";
     ocamlc.opt;

     flags = "";
     program = "${test_build_directory}/test_direct_access.bc";
     module = "";
     all_modules = "\
       string_monoid.cmo \
       string_monoid_no_mli.cmo \
       test_direct_access.cmo \
     ";
     ocamlc.opt;

     output = "test_direct_access.output";
     exit_status = "0";
     run;

     reference = "test_direct_access.reference";
     check-program-output;
   }{
     flags = "-as-parameter";
     module = "semigroup.mli";
     ocamlc.opt;

     flags = "";
     module = "category_intf.ml";
     ocamlc.opt;

     flags = "-as-parameter";
     module = "category.mli";
     ocamlc.opt;

     flags = "-parameter Semigroup -as-argument-for Monoid";
     module = "monoid_of_semigroup.mli";
     ocamlc.opt;

     module = "monoid_of_semigroup.ml";
     ocamlc.opt;

     flags = "-as-parameter";
     module = "list_element.mli";
     ocamlc.opt;

     flags = "-parameter List_element -as-argument-for Monoid";
     module = "list_monoid.mli list_monoid.ml";
     ocamlc.opt;

     flags = "-parameter Monoid";
     module = "monoid_utils.mli monoid_utils.ml";
     ocamlc.opt;
     {
       src = "ref_indirect.ml";
       dst = "bad_ref_indirect.ml";
       copy;

       flags = "";
       module = "bad_ref_indirect.ml";
       compiler_output2 = "bad_ref_indirect.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_ref_indirect.reference";
       check-ocamlc.opt-output;
     }{
       (* Linking an uninstantiated parameterised module is weird but should be harmless
          (it's just a module that exports a single functor). We should probably warn in
          this case, since it's probably not what the user meant to do. *)

       program = "${test_build_directory}/monoid_utils_as_program.bc";
       module = "";
       all_modules = "monoid_utils.cmo ";
       ocamlc.opt;

       output = "monoid_utils_as_program.output";
       run;

       reference = "monoid_utils_as_program.reference";
       check-program-output;
     }{
       flags = "-parameter Semigroup";
       module = "bad_instance_repeated_arg_name.ml";
       compiler_output2 = "bad_instance_repeated_arg_name.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_repeated_arg_name.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element";
       module = "bad_instance_arg_name_not_found.ml";
       compiler_output2 = "bad_instance_arg_name_not_found.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_arg_name_not_found.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element -no-alias-deps";
       module = "bad_instance_arg_name_not_found.ml";
       compiler_output2 = "bad_instance_arg_name_not_found.no-alias-deps.output";
       ocamlc_opt_exit_status = "0";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_arg_name_not_found.no-alias-deps.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element";
       module = "bad_instance_arg_value_not_arg.ml";
       compiler_output2 = "bad_instance_arg_value_not_arg.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_arg_value_not_arg.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element -no-alias-deps";
       module = "bad_instance_arg_value_not_arg.ml";
       compiler_output2 = "bad_instance_arg_value_not_arg.no-alias-deps.output";
       ocamlc_opt_exit_status = "0";
       ocamlc.opt;

       (* CR-someday lmaurer: Fix and enable *)
       reason = "expected failure: no warning raised";
       skip;

       compiler_reference2 = "bad_instance_arg_value_not_arg.no-alias-deps.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element";
       module = "bad_instance_arg_value_not_found.ml";
       compiler_output2 = "bad_instance_arg_value_not_found.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_arg_value_not_found.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element -no-alias-deps";
       module = "bad_instance_arg_value_not_found.ml";
       compiler_output2 = "bad_instance_arg_value_not_found.no-alias-deps.output";
       ocamlc_opt_exit_status = "0";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_arg_value_not_found.no-alias-deps.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter List_element";
       module = "bad_instance_wrong_mode.ml";
       compiler_output2 = "bad_instance_wrong_mode.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_instance_wrong_mode.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter Semigroup";
       module = "bad_ref_direct_imported.ml";
       compiler_output2 = "bad_ref_direct_imported.output";
       ocamlc_opt_exit_status = "2";
       ocamlc.opt;

       compiler_reference2 = "bad_ref_direct_imported.reference";
       check-ocamlc.opt-output;
     }{
       flags = "-parameter Category";
       module = "chain.mli chain.ml";
       ocamlc.opt;

       flags = "-parameter Category";
       module = "category_utils.mli category_utils.ml";
       ocamlc.opt;

       flags = "-parameter Monoid -as-argument-for Category";
       module = "category_of_monoid.mli category_of_monoid.ml";
       ocamlc.opt;
       {
         flags = "-parameter List_element";
         module = "bad_instance_arg_value_wrong_type.ml";
         compiler_output2 = "bad_instance_arg_value_wrong_type.output";
         ocamlc_opt_exit_status = "2";
         ocamlc.opt;

         compiler_reference2 = "bad_instance_arg_value_wrong_type.reference";
         check-ocamlc.opt-output;
       }{
         flags = "-parameter List_element -no-alias-deps";
         module = "bad_instance_arg_value_wrong_type.ml";
         compiler_output2 = "bad_instance_arg_value_wrong_type.no-alias-deps.output";
         ocamlc_opt_exit_status = "0";
         ocamlc.opt;

         (* CR-someday lmaurer: Fix and enable *)
         reason = "expected failure: no warning raised";
         skip;

         compiler_reference2 = "bad_instance_arg_value_wrong_type.no-alias-deps.reference";
         check-ocamlc.opt-output;
       }{
         flags = "-parameter Semigroup -parameter List_element -w -misplaced-attribute";
         module = "import.ml";
         ocamlc.opt;

         flags = "-as-argument-for Semigroup";
         module = "string_semigroup.mli";
         ocamlc.opt;

         module = "string_semigroup.ml";
         ocamlc.opt;

         module = "";
         flags = "-instantiate";
         program = "monoid_of_semigroup-String_semigroup.cmo";
         all_modules = "monoid_of_semigroup.cmo string_semigroup.cmo";
         ocamlc.opt;

         flags = "-as-argument-for List_element";
         module = "int_list_element.mli int_list_element.ml";
         ocamlc.opt;

         flags = "-as-argument-for List_element";
         module = "float_list_element.mli float_list_element.ml";
         ocamlc.opt;

         flags = "";
         module = "widget.mli widget.ml";
         ocamlc.opt;

         (* CR lmaurer: I'm indenting everything after these [bad_instantiate_*] tests
            under protest. See PR 2693 for a better way. *)

         {
           module = "";
           flags = "-instantiate";
           program = "int_list_element-String_semigroup.cmo";
           all_modules = "int_list_element.cmo string_semigroup.cmo";
           compiler_output2 = "bad_instantiate_not_parameterised.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           reason = "output depends on .cmo vs .cmx";
           skip;

           compiler_reference2 = "bad_instantiate_not_parameterised.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "list_monoid-Widget.cmo";
           all_modules = "list_monoid.cmo widget.cmo";
           compiler_output2 = "bad_instantiate_not_arg.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           reason = "output depends on .cmo vs .cmx";
           skip;

           compiler_reference2 = "bad_instantiate_not_arg.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "monoid_of_semigroup-Int_list_element-String_semigroup.cmo";
           all_modules =
             "monoid_of_semigroup.cmo int_list_element.cmo string_semigroup.cmo";
           compiler_output2 = "bad_instantiate_no_such_param.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           compiler_reference2 = "bad_instantiate_no_such_param.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "import-Int_list_element.cmo";
           all_modules = "import.cmo int_list_element.cmo";
           compiler_output2 = "bad_instantiate_missing_arg.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           compiler_reference2 = "bad_instantiate_missing_arg.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "list_monoid-Float_list_element-Int_list_element.cmo";
           all_modules = "list_monoid.cmo float_list_element.cmo int_list_element.cmo";
           compiler_output2 = "bad_instantiate_repeated_param.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           compiler_reference2 = "bad_instantiate_repeated_param.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "not_the_correct_target_name.cmo";
           all_modules = "list_monoid.cmo int_list_element.cmo";
           compiler_output2 = "bad_instantiate_wrong_target_name.output";
           ocamlc_opt_exit_status = "2";
           ocamlc.opt;

           reason = "output depends on .cmo vs .cmx";
           skip;

           compiler_reference2 = "bad_instantiate_wrong_target_name.reference";
           check-ocamlc.opt-output;
         }{
           module = "";
           flags = "-instantiate";
           program = "list_monoid-Int_list_element.cmo";
           all_modules = "list_monoid.cmo int_list_element.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "monoid_of_semigroup-String_semigroup.cmo";
           all_modules = "monoid_of_semigroup.cmo string_semigroup.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "monoid_utils-Monoid_of_semigroup--String_semigroup.cmo";
           all_modules = "monoid_utils.cmo monoid_of_semigroup-String_semigroup.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "category_of_monoid-List_monoid--Int_list_element.cmo";
           all_modules = "category_of_monoid.cmo list_monoid-Int_list_element.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "category_of_monoid-Monoid_of_semigroup--String_semigroup.cmo";
           all_modules = "category_of_monoid.cmo monoid_of_semigroup-String_semigroup.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "chain-Category_of_monoid--List_monoid---Int_list_element.cmo";
           all_modules = "chain.cmo category_of_monoid-List_monoid--Int_list_element.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "chain-Category_of_monoid--Monoid_of_semigroup---String_semigroup.cmo";
           all_modules = "chain.cmo category_of_monoid-Monoid_of_semigroup--String_semigroup.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "import-Int_list_element-String_semigroup.cmo";
           all_modules = "import.cmo int_list_element.cmo string_semigroup.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "category_utils-Category_of_monoid--List_monoid---Int_list_element.cmo";
           all_modules = "category_utils.cmo category_of_monoid-List_monoid--Int_list_element.cmo";
           ocamlc.opt;

           module = "";
           flags = "-instantiate";
           program = "category_utils-Category_of_monoid--Monoid_of_semigroup---String_semigroup.cmo";
           all_modules = "category_utils.cmo category_of_monoid-Monoid_of_semigroup--String_semigroup.cmo";
           ocamlc.opt;

           {
             flags = "-open Import -parameter Semigroup -parameter List_element -w -misplaced-attribute";
             module = "main.mli";
             ocamlc.opt;
             {
               flags = "-open Import -parameter Semigroup -parameter List_element -w -misplaced-attribute -i";
               module = "main.ml";
               compiler_output2 = "main.output";
               ocamlc.opt;

               compiler_reference2 = "main.reference";
               check-ocamlc.opt-output;
             }{
               module = "main.ml";
               ocamlc.opt;
               {
                 module = "";
                 flags = "-instantiate";
                 program = "main-Int_list_element-String_semigroup.cmo";
                 all_modules = "main.cmo int_list_element.cmo string_semigroup.cmo";
                 ocamlc.opt;

                 flags = "-w -misplaced-attribute";
                 module = "test_ocamlc_opt.ml";
                 ocamlc.opt;

                 flags = "";
                 program = "${test_build_directory}/test_ocamlc_opt.bc";
                 module = "";
                 all_modules = "\
                    string_semigroup.cmo \
                    monoid_of_semigroup.cmo \
                    monoid_of_semigroup-String_semigroup.cmo \
                    monoid_utils.cmo \
                    monoid_utils-Monoid_of_semigroup--String_semigroup.cmo \
                    int_list_element.cmo \
                    list_monoid.cmo \
                    list_monoid-Int_list_element.cmo \
                    category_of_monoid.cmo \
                    category_of_monoid-List_monoid--Int_list_element.cmo \
                    category_of_monoid-Monoid_of_semigroup--String_semigroup.cmo \
                    chain.cmo \
                    chain-Category_of_monoid--List_monoid---Int_list_element.cmo \
                    chain-Category_of_monoid--Monoid_of_semigroup---String_semigroup.cmo \
                    category_utils.cmo \
                    category_utils-Category_of_monoid--List_monoid---Int_list_element.cmo \
                    category_utils-Category_of_monoid--Monoid_of_semigroup---String_semigroup.cmo \
                    import.cmo \
                    import-Int_list_element-String_semigroup.cmo \
                    main.cmo \
                    main-Int_list_element-String_semigroup.cmo \
                    test_ocamlc_opt.cmo \
                 ";
                 ocamlc.opt;

                 output = "test_ocamlc_opt.output";
                 exit_status = "0";
                 run;

                 reference = "test.reference";
                 check-program-output;
               }
             }
           }{
             flags = "-as-parameter";
             module = "category_b.mli";
             ocamlc.opt;

             flags = "-parameter Category -as-argument-for Category_b";
             module = "category_b_of_category.mli category_b_of_category.ml";
             ocamlc.opt;

             flags = "-parameter Category -parameter Category_b -as-argument-for Category";
             module = "product_category.mli product_category.ml";
             ocamlc.opt;

             flags = "-parameter Semigroup -parameter List_element -w -misplaced-attribute";
             module = "import_multi_arg.ml";
             ocamlc.opt;

             flags = "-parameter Semigroup -parameter List_element -w -misplaced-attribute";
             module = "main_multi_arg.mli";
             ocamlc.opt;

             {
               flags = "-parameter Semigroup -parameter List_element -w -misplaced-attribute -i";
               module = "main_multi_arg.ml";
               compiler_output2 = "main_multi_arg.output";
               ocamlc.opt;

               compiler_reference2 = "main_multi_arg.reference";
               check-ocamlc.opt-output;
             }{
               module = "main_multi_arg.ml";
               ocamlc.opt;
             }
           }
         }
       }
     }
   }
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/test_ocamlc_opt.ml.
   Copies of bad_alias_of_param.ml, bad_alias_of_param.reference, bad_arg_impl.ml, bad_arg_impl.reference, bad_arg_intf.mli, bad_arg_intf.reference, bad_instance_arg_name_not_found.ml, bad_instance_arg_name_not_found.no-alias-deps.reference, bad_instance_arg_name_not_found.reference, bad_instance_arg_value_not_arg.ml, bad_instance_arg_value_not_arg.no-alias-deps.reference, bad_instance_arg_value_not_arg.reference, bad_instance_arg_value_not_found.ml, bad_instance_arg_value_not_found.no-alias-deps.reference, bad_instance_arg_value_not_found.reference, bad_instance_arg_value_wrong_type.ml, bad_instance_arg_value_wrong_type.no-alias-deps.reference, bad_instance_arg_value_wrong_type.reference, bad_instance_repeated_arg_name.ml, bad_instance_repeated_arg_name.reference, bad_instance_wrong_mode.ml, bad_instance_wrong_mode.reference, bad_instantiate_missing_arg.reference, bad_instantiate_no_such_param.reference, bad_instantiate_not_arg.reference, bad_instantiate_not_parameterised.reference, bad_instantiate_repeated_param.reference, bad_instantiate_wrong_target_name.reference, bad_param_param.mli, bad_param_param.reference, bad_ref_direct.ml, bad_ref_direct.reference, bad_ref_direct_imported.ml, bad_ref_direct_imported.reference, bad_ref_indirect.reference, category.mli, category_b.mli, category_b_of_category.ml, category_b_of_category.mli, category_intf.ml, category_of_monoid.ml, category_of_monoid.mli, category_utils.ml, category_utils.mli, chain.ml, chain.mli, float_list_element.ml, float_list_element.mli, import.ml, import_multi_arg.ml, int_list_element.ml, int_list_element.mli, list_element.mli, list_monoid.ml, list_monoid.mli, main.ml, main.mli, main.reference, main_multi_arg.ml, main_multi_arg.mli, main_multi_arg.reference, monoid.mli, monoid_of_semigroup.ml, monoid_of_semigroup.mli, monoid_utils.ml, monoid_utils.mli, monoid_utils_as_program.reference, product_category.ml, product_category.mli, ref_indirect.ml, semigroup.mli, string_monoid.ml, string_monoid.mli, string_semigroup.ml, string_semigroup.mli, test.reference, test_direct_access.ml, test_direct_access.reference, widget.ml, widget.mli from testsuite/tests/templates/basic. *)

module M =
  Main(List_element)(Int_list_element)(Semigroup)(String_semigroup)
  [@jane.non_erasable.instances]

let ints =
  M.append3_lists
    [4; 8]
    (M.concat_lists [[15]; []])
    (M.concat_chain_lists [[]; [16; -1]; []; [23; 42]])

let greeting =
  match
    M.concat_string_options [Some "Hello "; None; Some "world"; Some "!\n"; None]
  with
  | Some greeting -> greeting
  | None -> assert false

let ints_line =
  List.map (fun i -> if i > 0 then Some (Format.sprintf " %i" i) else None) ints
  |> M.concat_semi

let s = M.append3_semi (Some greeting) ints_line None |> Option.get

let () = print_endline s
