open Test_tc
open Test_stack
open TestUtils

let () = 
  let open Alcotest in
  run
  "public"
  [
    "typecheck", [
      test_case "tc_bool"         `Quick test_typecheck_and;
      test_case "tc_err"          `Quick test_typecheck2;
      test_case "tc_div"          `Quick test_typecheck_div;
      test_case "tc_and"          `Quick test_typecheck_and;
      test_case "tc_add"          `Quick (run_test ~mode:Typecheck test_add);
      test_case "tc_add2"         `Quick test_typecheck_add;
      test_case "tc_mult"         `Quick test_typecheck_mult;
      test_case "tc_sub"          `Quick test_typecheck_sub;  
      test_case "tc_div2"         `Quick test_typecheck_div2;
      test_case "tc_and2"         `Quick test_typecheck_and2;
      test_case "tc_or"           `Quick test_typecheck_or;
      test_case "tc_not"          `Quick test_typecheck_not;     
      test_case "tc_if_else"      `Quick test_typecheck_else;
      test_case "tc_for"          `Quick test_typecheck_for;
      test_case "tc_if_guard"     `Quick test_typecheck_if;
      test_case "tc_print"        `Quick test_typecheck_print;
      test_case "tc_while1"       `Quick test_typecheck_while1;
      test_case "tc_while2"       `Quick test_typecheck_while2;
      test_case "tc_for2"         `Quick test_typecheck_for67;
      test_case "tc_multi"        `Quick test_typecheck_multi;
    ];
    "stackmachine", [
      test_case "sm_literals"               `Quick sm_literals;
      test_case "sm_arithmetic"             `Quick sm_arithmetic;
      test_case "sm_comparisons"            `Quick sm_comparisons;
      test_case "sm_declare_assign_simple"  `Quick sm_declare_assign_simple;
      test_case "sm_declare_assign_expr"    `Quick sm_declare_assign_expr;
      test_case "sm_if"                     `Quick sm_if;
      test_case "sm_while"                  `Quick sm_while;
      test_case "sm_for"                    `Quick sm_for;
      test_case "sm_complex"                `Quick sm_complex;
      test_case "sm_multi_simple"           `Quick sm_multi_simple;
      test_case "sm_multi_some_param"       `Quick sm_multi_some_param;
    ];
  ]