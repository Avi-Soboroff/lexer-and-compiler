(* Compiler: SmallC AST -> stack machine program *)
val compile_expr : SmallCTypes.expr -> Stackmachine_utils.program
val compile_stmt : SmallCTypes.stmt -> Stackmachine_utils.program
val compile      : SmallCTypes.defn -> Stackmachine_utils.program