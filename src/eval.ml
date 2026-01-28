open SmallCTypes
open Utils
open TokenTypes

exception TypeError of string
exception DeclareError of string
exception DivByZeroError

(*For env*)
let rec get_from_env id env = match env with 
  |[] -> raise (DeclareError("Variable not in environment"))
  |(str, value)::t -> if str=id then (value) else (get_from_env id t)

let rec in_env id env = match env with 
  |[] -> false 
  |(str, value)::t -> if str=id then true else (in_env id t)

let change_env (id:string) (new_val:value) (env:environment) : environment = 
  let new_env = List.filter (fun el -> match el with 
    |(str, _) -> not (str = id)
  ) env in 
  new_env @ [(id, new_val)]

let rec print_env env = match env with 
  |[] -> ()
  |(str, value)::t -> 
    let () = print_string (str ^ " : ") in 
    match value with 
      |Int_Val v -> let () = print_int v in 
      let () = print_string ", " in 
    print_env t
      |Bool_Val b -> let () = print_string (string_of_bool b) in  
      let () = print_string ", " in 
    print_env t 
    


(*Methods*)
let rec eval_expr (env:environment) (t:expr) : value = match t with 
  | Int i -> Int_Val i
  | Bool b -> Bool_Val b 

  | Add (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Int_Val n1, Int_Val n2 -> Int_Val (n1 + n2)
        | _, _ -> raise (TypeError("Arithmetic on non-integer")))

  | Mult (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Int_Val n1, Int_Val n2 -> Int_Val (n1 * n2)
        | _, _ -> raise (TypeError("Arithmetic on non-integer")))
      
  | Sub (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Int_Val n1, Int_Val n2 -> Int_Val (n1 - n2)
        | _, _ -> raise (TypeError("Arithmetic on non-integer")))

  | Div (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Int_Val n1, Int_Val 0 -> raise DivByZeroError
        | Int_Val n1, Int_Val n2 -> Int_Val (n1 / n2)
        | _, _ -> raise (TypeError("Arithmetic on non-integer")))

  | Pow (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Int_Val n1, Int_Val n2 -> Int_Val (int_of_float ((float_of_int n1) ** (float_of_int n2)))
        | _, _ -> raise (TypeError("Arithmetic on non-integer")))

  | Greater (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with
        | Int_Val n1, Int_Val n2 -> Bool_Val (n1 > n2)
        | _, _ -> raise (TypeError("Comparison on non-integer")))
        
  | GreaterEqual (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with
        | Int_Val n1, Int_Val n2 -> Bool_Val (n1 >= n2)
        | _, _ -> raise (TypeError("Comparison on non-integer")))
        
  | Less (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with
        | Int_Val n1, Int_Val n2 -> Bool_Val (n1 < n2)
        | _, _ -> raise (TypeError("Comparison on non-integer")))
        
  | LessEqual (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with
        | Int_Val n1, Int_Val n2 -> Bool_Val (n1 <= n2)
        | _, _ -> raise (TypeError("Comparison on non-integer")))
        
  | Or (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Bool_Val n1, Bool_Val n2 -> Bool_Val (n1 || n2)
        | _, _ -> raise (TypeError("Boolean arithmetic on non-boolean")))
                
  | And (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        | Bool_Val n1, Bool_Val n2 -> Bool_Val (n1 && n2)
        | _, _ -> raise (TypeError("Boolean arithmetic on non-boolean")))
                        
  | Not exp -> 
      let exp_val = eval_expr env exp in 
      (match exp_val with
        | Bool_Val n -> Bool_Val (not n)
        | _ -> raise (TypeError("Boolean arithmetic on non-boolean")))
                        
  | Equal (lhs, rhs) -> 
      let lhs_val = eval_expr env lhs in 
      let rhs_val = eval_expr env rhs in 
      (match lhs_val, rhs_val with 
        |Int_Val i1, Int_Val i2 -> Bool_Val (i1 = i2)
        |Bool_Val b1, Bool_Val b2 -> Bool_Val (b1 = b2)
        |_ -> raise (TypeError("Comparison of two unequal types")))
                                
  | NotEqual (lhs, rhs) -> 
    let lhs_val = eval_expr env lhs in 
    let rhs_val = eval_expr env rhs in 
    (match lhs_val, rhs_val with 
      |Int_Val i1, Int_Val i2 -> Bool_Val (i1 <> i2)
      |Bool_Val b1, Bool_Val b2 -> Bool_Val (b1 <> b2)
      |_ -> raise (TypeError("Comparison of two unequal types")))

  | ID str -> 
      get_from_env str env 



  

let rec eval_stmt (env:environment) (s:stmt) : environment = match s with 
    |NoOp -> env 
    |Seq (lhs, rhs) -> 
      let env = eval_stmt env lhs in 
      eval_stmt env rhs 
    
    |If (stmt, true_cond, false_cond) -> 
      let stmt = eval_expr env stmt in 
      (match stmt with 
        |Bool_Val b -> if b then (eval_stmt env true_cond) else (eval_stmt env false_cond)
        |_ -> raise (TypeError("If condition is non-boolean")))

    |Declare (type_val, id) -> 
      if in_env id env then raise(DeclareError("Variable re-declared: " ^ id))
      else (match type_val with 
      |Int_Type -> env@[(id, Int_Val 0)]
      |Bool_Type -> env@[(id, Bool_Val false)])

    |Assign (str, exp) -> 
      let new_val = eval_expr env exp in 
      let old_val = get_from_env str env in 
      (match old_val, new_val with 
        |Int_Val _, Int_Val _ -> change_env str new_val env 
        |Bool_Val _, Bool_Val _ -> change_env str new_val env 
        |_ -> raise (TypeError("Invalid variable type for re-assignment")))

    |Print expr -> 
      let to_print = eval_expr env expr in 
      (match to_print with 
        |Int_Val i -> let () = print_output_int i in 
                      let () = print_output_string "\n" in 
                        env 
        |Bool_Val b -> let () = print_output_bool b in 
                      let () = print_output_string "\n" in 
                        env )

    |While (expr, stmt) -> 

      let rec exec_while expr stmt env = 
        let expr_result = eval_expr env expr in 
        (match expr_result with 
          |Bool_Val false -> env 
          |Bool_Val true -> exec_while expr stmt (eval_stmt env stmt) 
          |_ -> raise (TypeError("While condition is non-boolean")))
      in

      exec_while expr stmt env 

    |For (str, expr1, expr2, stmt) -> 
      
      let rec exec_for id upper_bound env stmt = 
        if upper_bound <= (get_from_env id env) then env else 
          let env = eval_stmt env stmt in 
          let current_inc = get_from_env id env in 
          (match current_inc with 
            |Int_Val v -> 
              let env = change_env id (Int_Val (v + 1)) env in 
              exec_for id upper_bound env stmt
            |_ -> raise (TypeError("Invalid Incrementation"))
          )
      in

      let lower_bound = eval_expr env expr1 in 
      let upper_bound = eval_expr env expr2 in 

      match lower_bound, upper_bound with 
        |Int_Val l, Int_Val h -> 
          let env = if not (in_env str env) then env @[(str,lower_bound)]
            else (change_env str lower_bound env) in
          exec_for str upper_bound env stmt 
        |_ -> raise (TypeError("Bounds of for loop are non-integer"))



(*For testing*)
let stmt_env : environment = [("x", Int_Val(1)); ("p", Bool_Val(false))]
let expr_env : environment = stmt_env @ [("y", Int_Val(6)); ("q", Bool_Val(true))]