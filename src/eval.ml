open SmallCTypes
open Utils

exception TypeError of string
exception DeclareError of string
exception DivByZeroError

(*
THIS FILE IS FOR STUDENT TESTING PURPOSES ONLY
and
IS NOT NEEDED for student testing - it is only
here if you wish to make the tests closer to
property-based than they are by default.

YOU DO NOT NEED TO TOUCH IT UNLESS YOU WISH TO
MAKE USE OF assert_sm_matches_eval's ABILITY TO
AUTOMATICALLY USE YOUR eval CODE TO AUTO-FILL
expected_eval_output
*)

(*
If you would like to do so, you MUST change your eval
to work with the new SmallC type - specifically, all sequences
are replaced with lists instead and similar such changes
*)

let rec eval_expr env expr = failwith "copy me over from project 3 WITH CHANGES for testing"

and eval_stmt env expr = failwith "copy me over from project 3 WITH CHANGES for testing"

(* 
One of several changes that need to happen:

anything that used to match on
| Multi(Fun(rt, nm, params, body), rest) -> 
or possibly
| Multi(thefun, rest) -> 

should now match on
| Defns(Fun(rt, nm, params, body)::rest) ->
or possibly
| Defns(thefun::rest) -> 

instead.
*)
let rec eval env expr = failwith "copy me over from project 3 WITH CHANGES for testing"

(* UNCOMMENT THIS DEFINITION *)
(* let eval_or_none env expr = Some(eval env expr) *)
(* COMMENT THIS DEFINITION OUT *)
let eval_or_none env expr = None
