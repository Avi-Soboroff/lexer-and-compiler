open SmallCTypes

type var_env = (string * data_type) list

            (*  name     ret_type    param_name  param_type   *)
type fun_env = (string * (data_type * (string * data_type) list)) list

(* This function takes in a list of tuples, which the tuples are (string * data_type). The next argument is
a list of nested tuples. *)
let rec typecheck_expr (fenv : fun_env) (venv : var_env) expr = 
  match expr with
  | Int n -> Int_Type
  | Bool b -> Bool_Type
  | ID x ->
    (match List.assoc_opt x venv with
    | Some t -> t
    | None -> raise (DeclareError "Unbound variable"))
  | Add (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in
    (match (t1, t2) with
    | (Int_Type, Int_Type) -> Int_Type
    | _ -> raise (TypeError "Must be 2 integers"))
  | Sub (e1, e2) -> 
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in
    (match (t1, t2) with
    | (Int_Type, Int_Type) -> Int_Type
    | _ -> raise (TypeError "Must be 2 integers"))
  | Mult (e1, e2) -> 
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in
    (match (t1, t2) with
    | (Int_Type, Int_Type) -> Int_Type
    | _ -> raise (TypeError "Must be 2 integers"))
  | Div (e1, e2) -> 
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in
    (match (t1, t2) with
    | (Int_Type, Int_Type) -> Int_Type
    | _ -> raise (TypeError "Must be 2 integers"))
  | Pow (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    (match (t1, t2) with
    | (Int_Type, Int_Type) -> Int_Type
    | _ -> raise (TypeError "Must be 2 integers"))
  | And (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    (match (t1, t2) with
    | (Bool_Type, Bool_Type) -> Bool_Type
    | _ -> raise (TypeError "Must be 2 bools"))
  | Or (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    (match (t1, t2) with
    | (Bool_Type, Bool_Type) -> Bool_Type
    | _ -> raise (TypeError "Must be 2 bools"))
  | Not e1 ->
    let t1 = typecheck_expr fenv venv e1 in 
    (match t1 with
    | Bool_Type -> Bool_Type
    | _ -> raise (TypeError "Must be a bool"))
  | Greater (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | Less (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | GreaterEqual (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | LessEqual (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | Equal (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | NotEqual (e1, e2) ->
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in 
    if t1 = t2 then Bool_Type
    else raise (TypeError "Types must match")
  | Call (f, args) ->
    let funct = List.assoc_opt f fenv in
    (match funct with
    | None -> raise (DeclareError "Unknown function")
    | Some (ret_type, params) ->
    if List.length args <> List.length params then
      raise (TypeError "Wrong number of arguments")
    else begin
      List.iter2 (fun arg (_, param_type) ->
        let t = typecheck_expr fenv venv arg in
        if t <> param_type then raise (TypeError "Argument type mismatch")
      ) args params;
      ret_type  
    end)

and typecheck_stmt (fenv : fun_env) (venv : var_env) stmt = 
  match stmt with
  | Declare (t, x) ->
    (x, t) :: venv
  | Assign (x, e) ->
    let t1 = (match List.assoc_opt x venv with
              | Some t -> t
              | None -> raise (DeclareError x)) in
    let t2 = typecheck_expr fenv venv e in
    if t1 = t2 then venv
    else raise (TypeError "mismatch")
  | Print e ->
    let _ = typecheck_expr fenv venv e in venv
  | Return e ->
    let _ = typecheck_expr fenv venv e in venv
  | If (e, ts, es) ->
    let t = typecheck_expr fenv venv e in
    if t <> Bool_Type then raise (TypeError "type must be bool")
    else 
      let venv' = List.fold_left (fun env s -> typecheck_stmt fenv env s) venv ts in
      let venv'' = List.fold_left (fun env s -> typecheck_stmt fenv env s) venv es in
      venv' @ venv''
  | While (e, ws) ->
    let t = typecheck_expr fenv venv e in
    if t <> Bool_Type then raise (TypeError "type must be bool")
    else
      let venv' = List.fold_left (fun env s -> typecheck_stmt fenv env s) venv ws in
      venv'
  | For (x, e1, e2, body) ->
    let venv' = (match List.assoc_opt x venv with
                | Some t -> if t = Int_Type then venv
                            else raise (TypeError "for variable must be int")
                | None -> (x, Int_Type) :: venv) in
    let t1 = typecheck_expr fenv venv e1 in
    let t2 = typecheck_expr fenv venv e2 in
    if t1 <> Int_Type || t2 <> Int_Type then raise (TypeError "for range must be int")
    else
      List.fold_left (fun env s -> typecheck_stmt fenv env s) venv' body
  | _ -> raise (TypeError "expr not supported")

and typecheck_defn defn = 
  let rec get_env = function
    | Defns lst -> List.fold_left (fun acc d -> acc @ get_env d) [] lst
    | Fun f -> [(f.name, (f.ret_type, f.params))]
    | Main _ -> []
  in
  let fenv = get_env defn in
  let rec verify = function
    | Defns l -> List.for_all verify l
    | Main stmts -> 
        let _ = List.fold_left (fun env s -> typecheck_stmt fenv env s) [] stmts in true
    | Fun f ->
        let venv = f.params in 
        let _ = List.fold_left (fun env s -> typecheck_stmt fenv env s) venv f.body in true
  in
  verify defn

(* Fold through all statements in input list *)
let rec typecheck stmts = 
  let _ = List.fold_left (fun env s -> typecheck_stmt [] env s) [] stmts in
  true