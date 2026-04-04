open P4
open SmallCTypes
open TestUtils

(*
Note:

Read through testUtils.ml to see what `assert_sm_matches_eval` does.

Specifically, the complete value of the `bindings` list does not matter.
All that needs to happen is that the "return" value matches the expected return value
after your compiler output is passed to the stack machine runner.
*)

let sm_literals _ =
  assert_sm_matches_eval 
    (Main [Return (Int 0)])
    (Some {defns = []; bindings = [("return", Int_Val 0)]});
  assert_sm_matches_eval
    (Main [Return (Int 42)])
    (Some {defns = []; bindings = [("return", Int_Val 42)]});
  assert_sm_matches_eval
    (Main [Return (Int (-10))])
    (Some {defns = []; bindings = [("return", Int_Val (-10))]});
  assert_sm_matches_eval
    (Main [Return (Bool true)])
    (Some {defns = []; bindings = [("return", Bool_Val true)]});
  assert_sm_matches_eval
    (Main [Return (Bool false)])
    (Some {defns = []; bindings = [("return", Bool_Val false)]})

let sm_arithmetic _ =
  (* Add *)
  assert_sm_matches_eval
    (Main [Return (Add (Int 3, Int 4))])
    (Some {defns = []; bindings = [("return", Int_Val 7)]});
  assert_sm_matches_eval
    (Main [Return (Add (Int (-6), Int 10))])
    (Some {defns = []; bindings = [("return", Int_Val 4)]});
  (* Sub *)
  assert_sm_matches_eval
    (Main [Return (Sub (Int 50, Int 8))])
    (Some {defns = []; bindings = [("return", Int_Val 42)]});
  assert_sm_matches_eval
    (Main [Return (Sub (Int 3, Int 7))])
    (Some {defns = []; bindings = [("return", Int_Val (-4))]});
  (* Mult *)
  assert_sm_matches_eval
    (Main [Return (Mult (Int 6, Int 7))])
    (Some {defns = []; bindings = [("return", Int_Val 42)]});
  assert_sm_matches_eval
    (Main [Return (Mult (Int 5, Int (-2)))])
    (Some {defns = []; bindings = [("return", Int_Val (-10))]})

let sm_comparisons _ =
  assert_sm_matches_eval
    (Main [Return (Equal        (Int 7, Int 7))])
    (Some {defns = []; bindings = [("return", Bool_Val true)]});
  assert_sm_matches_eval
    (Main [Return (Equal        (Int 7, Int 8))])
    (Some {defns = []; bindings = [("return", Bool_Val false)]});
  assert_sm_matches_eval
    (Main [Return (NotEqual     (Int 7, Int 8))])
    (Some {defns = []; bindings = [("return", Bool_Val true)]});
  assert_sm_matches_eval
    (Main [Return (NotEqual     (Int 7, Int 7))])
    (Some {defns = []; bindings = [("return", Bool_Val false)]})

let sm_declare_assign_simple _ =
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Return (ID "a")])
    (Some {defns = []; bindings = [("return", Int_Val 0); ("a", Int_Val 0)]});
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Assign ("a", Int 100); Return (ID "a")])
    (Some {defns = [];
    bindings = [("return", Int_Val 100); ("a", Int_Val 100); ("a", Int_Val 0)]});
  assert_sm_matches_eval
    (Main [Declare (Bool_Type, "a"); Return (ID "a")])
    (Some {defns = []; bindings = [("return", Bool_Val false); ("a", Bool_Val false)]});
  assert_sm_matches_eval
    (Main [Declare (Bool_Type, "a"); Assign ("a", Bool true); Return (ID "a")])
    (Some {defns = [];
    bindings = [("return", Bool_Val true); ("a", Bool_Val true); ("a", Bool_Val false)]})

let sm_declare_assign_expr _ =
  (* a = 2 + 5 * 4^3 *)
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a");
           Assign ("a", Add (Int 2, Mult (Int 5, Pow (Int 4, Int 3))));
           Return (ID "a")])
    (Some {defns = [];
    bindings = [("return", Int_Val 322); ("a", Int_Val 322); ("a", Int_Val 0)]})

let sm_if _ =
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Assign ("a", Int 100);
           If (Greater (ID "a", Int 10),
               [Assign ("a", Int 200)],
               []);
           Return (ID "a")])
    (Some {defns = [];
    bindings =
      [("return", Int_Val 200); ("a", Int_Val 200); ("a", Int_Val 100);
      ("a", Int_Val 0)]});
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Assign ("a", Int 100);
           If (Less (ID "a", Int 10),
               [Assign ("a", Int 999)],
               [Assign ("a", Int 200)]);
           Return (ID "a")])
    (Some {defns = [];
    bindings =
      [("return", Int_Val 200); ("a", Int_Val 200); ("a", Int_Val 100);
      ("a", Int_Val 0)]})

let sm_while _ =
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Assign ("a", Int 10);
           Declare (Int_Type, "b"); Assign ("b", Int 1);
           While (Less (ID "b", ID "a"),
                  [Print (ID "b"); Assign ("b", Add (ID "b", Int 2))]);
           Return (Int 67)])
    (Some {defns = [];
    bindings =
      [("return", Int_Val 67); ("b", Int_Val 11); ("b", Int_Val 9);
      ("b", Int_Val 7); ("b", Int_Val 5); ("b", Int_Val 3); ("b", Int_Val 1);
      ("b", Int_Val 0); ("a", Int_Val 10); ("a", Int_Val 0)]})

let sm_for _ =
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a");
           For ("a", Int 1, Int 10, [Print (ID "a")]);
           Return (ID "a")])
    (Some {defns = [];
    bindings =
      [("return", Int_Val 11); ("a", Int_Val 11); ("a", Int_Val 10);
      ("a", Int_Val 9); ("a", Int_Val 8); ("a", Int_Val 7); ("a", Int_Val 6);
      ("a", Int_Val 5); ("a", Int_Val 4); ("a", Int_Val 3); ("a", Int_Val 2);
      ("a", Int_Val 1); ("a", Int_Val 0)]})

let sm_complex _ =
  assert_sm_matches_eval
    (Main [Declare (Int_Type, "a"); Assign ("a", Int 100);
           Declare (Int_Type, "b");
           If (Greater (ID "a", Int 10),
               [Assign ("a", Int 200)],
               [Assign ("b", Int 10);
                While (Less (ID "b", ID "a"),
                       [Assign ("b", Add (ID "b", Int 20))]);
                Assign ("a", Int 300)]);
           Return (ID "a")])
    (Some {defns = [];
    bindings =
      [("return", Int_Val 200); ("a", Int_Val 200); ("b", Int_Val 0);
      ("a", Int_Val 100); ("a", Int_Val 0)]})

let sm_multi_simple _ =
  assert_sm_matches_eval
    (Defns [
        Fun {
          ret_type = Int_Type;
          name = "somename";
          params = [];
          body = [Return (Int 3)]
        };
        Main [
          Return (Call ("somename", []))
        ]
      ])
    (Some {defns = [("somename", {ret_type = Int_Type; name = "somename"; params = []; body = [P4.SmallCTypes.Return (Int 3)]})];
    bindings = [("return", Int_Val 3)]})

let sm_multi_some_param _ =
  assert_sm_matches_eval
    (Defns [
        Fun {
          ret_type = Int_Type;
          name = "somename";
          params = [("y", Int_Type)];
          body = [Return (ID "y")]
        };
        Main [
          Declare (Int_Type, "a");
          Assign ("a", Int 3);
          Return (Call ("somename", [ID "a"]))
        ]
      ])
    (Some {defns = [("somename", {ret_type = Int_Type; name = "somename"; params = [("y", Int_Type)]; body = [P4.SmallCTypes.Return (ID "y")]})];
    bindings = [("return", Int_Val 3); ("a", Int_Val 3); ("a", Int_Val 0)]})