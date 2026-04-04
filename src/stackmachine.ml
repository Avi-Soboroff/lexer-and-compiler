open Stackmachine_utils

(* ------------------------------------------------------------------ *)
(*  Compiler: SmallC AST -> program         TODO                      *)
(* ------------------------------------------------------------------ *)

(* Generate a unique label string on each call - fresh_label function provided in utils file *)


(*
IMPORTANT NOTE:
SmallCTypes constructors (Add, Or, Not, Declare, Return, …)
share names with instr constructors.

You therefore MUST USE the qualified SmallCTypes.* names in patterns and leave bare names for instr.

Aka, to match on the AST Int constructor, do not do:
match e with
  | Int i -> ...
As this will match on the Add instr instead of the Add SmallCType

Instead, do:
match e with
  | SmallCTypes.Int i -> ...
*)

let rec compile_expr (e : SmallCTypes.expr) : Stackmachine_utils.program = failwith "unimplemented"

let rec compile_stmt (s : SmallCTypes.stmt) : Stackmachine_utils.program = failwith "unimplemented"

let compile (d : SmallCTypes.defn) : Stackmachine_utils.program = failwith "unimplemented"