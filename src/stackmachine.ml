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

(* compiles expressions into stack machine instructions. left on top of stack*)
let rec compile_expr (e : SmallCTypes.expr) : Stackmachine_utils.program = 
  match e with
  | SmallCTypes.Int n -> [Push n]
  | SmallCTypes.Bool b -> if b = true then [Push 1] else [Push 0]
  | SmallCTypes.ID x -> [Load x]
  | SmallCTypes.Add (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Add]
  | SmallCTypes.Sub (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Sub]
  | SmallCTypes.Mult (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Mul]
  | SmallCTypes.Div (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Div]
  | SmallCTypes.Pow (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Pow]
  | SmallCTypes.Greater (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Gt]
  | SmallCTypes.Less (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Lt]
  | SmallCTypes.GreaterEqual (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Gte]
  | SmallCTypes.LessEqual (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Lte]
  | SmallCTypes.Equal (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Eq]
  | SmallCTypes.NotEqual (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Neq]
  | SmallCTypes.Or (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [Or]
  | SmallCTypes.And (e1, e2) -> 
    compile_expr e1 @ compile_expr e2 @ [And]
  | SmallCTypes.Not e1 -> 
    compile_expr e1 @ [Not]
  | SmallCTypes.Call (f, args) -> 
    let compiled_arg = List.fold_left (fun acc arg -> acc @ compile_expr arg) [] args in
    compiled_arg @ [Call (f, List.length args)]

(* These are not stored on the stack *)
let rec compile_stmt (s : SmallCTypes.stmt) : Stackmachine_utils.program = 
  match s with
  | SmallCTypes.Declare (_, x) -> [Declare x]
  | SmallCTypes.Assign (x, e) ->
    compile_expr e @ [Store x]
  | SmallCTypes.Print e ->
    compile_expr e @ [Print]
  | SmallCTypes.Return e -> 
    compile_expr e @ [Return]
  | SmallCTypes.If (e, ts, es) ->
    let l_else = fresh_label "else" in
    let l_end = fresh_label "end" in
    compile_expr e @
    [BranchIfFalse l_else] @
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] ts @
    [Jump l_end] @
    [Label l_else] @
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] es @
    [Label l_end]
  | SmallCTypes.While (e, body) ->
    let l_start = fresh_label "start" in
    let l_end = fresh_label "end" in
    [Label l_start] @
    compile_expr e @
    [BranchIfFalse l_end] @
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] body @
    [Jump l_start] @
    [Label l_end]
  | SmallCTypes.For (x, e1, e2, body) ->
    let l_start = fresh_label "start" in
    let l_body = fresh_label "body" in
    let l_end = fresh_label "end" in
    compile_expr e1 @
    [Store x] @
    [Label l_start] @
    [Load x] @
    compile_expr e2 @
    [Gt] @
    [BranchIfFalse l_body] @
    [Jump l_end] @
    [Label l_body] @
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] body @
    [Load x] @
    [Push 1] @
    [Add] @
    [Store x] @
    [Jump l_start] @
    [Label l_end]

let rec compile (d : SmallCTypes.defn) : Stackmachine_utils.program = 
  let compile_fun (fd : SmallCTypes.func_def) =
    [Label fd.name] @
    List.map (fun (name, _) -> Declare name) fd.params @
    List.map (fun (name, _) -> Store name) (List.rev fd.params) @ (* Stores the params in reverse order to match stack push order *)
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] fd.body
  in
  match d with
  | SmallCTypes.Main stmts ->
    List.fold_left (fun acc s -> acc @ compile_stmt s) [] stmts
  | SmallCTypes.Fun f ->
    compile_fun f
  | SmallCTypes.Defns ds ->
    let main_code = List.fold_left (fun acc d ->
      match d with
      | SmallCTypes.Main stmts -> acc @ List.fold_left (fun a s -> a @ compile_stmt s) [] stmts
      | _ -> acc) [] ds in
    let fun_code = List.fold_left (fun acc d ->
      match d with
      | SmallCTypes.Fun f -> acc @ compile_fun f
      | _ -> acc) [] ds in
    main_code @ fun_code