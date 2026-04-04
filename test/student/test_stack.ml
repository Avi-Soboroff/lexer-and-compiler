open P4
open SmallCTypes
open Eval
open Stackmachine_utils
open Stackmachine
open TestUtils

module A = Alcotest

let sm_literals _ =
  assert_sm_matches_eval
    (main [Return (Int 0)])
    (Some {defns = []; bindings = [("return", Int_Val 0)]});;