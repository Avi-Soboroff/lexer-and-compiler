open Test_tc
open Test_stack
open TestUtils

let () = 
  let open Alcotest in
  run
  "student"
  [
    "student_typecheck", [
      test_case "student_tc_default"         `Quick test_typecheck_and;
    ];
    "student_stackmachine", [
      test_case "student_sm_default"     `Quick sm_literals;
    ];
  ]