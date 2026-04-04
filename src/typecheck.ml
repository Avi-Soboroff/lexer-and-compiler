open SmallCTypes

type var_env = (string * data_type) list
type fun_env = (string * (data_type * (string * data_type) list)) list

let rec typecheck_expr (fenv : fun_env) (venv : var_env) expr = failwith "unimplemented"

and typecheck_stmt (fenv : fun_env) (venv : var_env) stmt = failwith "unimplemented"

and typecheck_defn defn = failwith "unimplemented"

let rec typecheck stmts = failwith "unimplemented"