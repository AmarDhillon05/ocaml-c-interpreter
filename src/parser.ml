open SmallCTypes
open Utils
open TokenTypes

exception InvalidInputException of string

let lookahead (toks : token list) : token =
  match toks with
  | [] -> raise (InvalidInputException "No more tokens")
  | h::_ -> h

let match_token (toks : token list) (tok : token) : token list =
  match toks with
  | [] -> raise (InvalidInputException(string_of_token tok))
  | h::t when h = tok -> t
  | h::_ -> raise (InvalidInputException("Did not find matched token"))

let rec print_toks toks = match toks with 
  | [] -> ()
  | h::t -> let () = print_string (string_of_token h) in 
            let () = print_string ("  ") in 
            print_toks t

let cut_from_start str n = String.sub str n ((String.length str) - n)
let rec cut_from_start_list lst n =
  match lst, n with
  | [], _ -> []  
  | _, 0 -> lst  
  | _::tl, _ -> cut_from_start_list tl (n - 1)  

let rec find_between lst item1 item2 found = match lst with 
  [] -> if not found then raise (InvalidInputException("Invalid Syntax")) else []
  | h::t -> if not found && item1 = h then (find_between t item1 item2 true)
  else if found && item2 = h && not (List.mem item2 t) then []
  else if found then h::(find_between t item1 item2 true)
  else (find_between t item1 item2 false)

let rec find_balanced lst left_token right_token count = match lst with 
  [] -> []
  | h::t -> if h = left_token then h::(find_balanced t left_token right_token (count+1)) 
    else if h = right_token && count = 1 then [h]
    else if h = right_token then h::(find_balanced t left_token right_token (count-1))
    else h::(find_balanced t left_token right_token count)

let rec after lst item = match lst with 
  | [] -> raise (InvalidInputException("Invalid Syntax"))
  | h::t -> if h = item then t else (after t item)

(* PrimaryExpr *)
and parse_primary_expr toks =
  match lookahead toks with
  | Tok_Int n -> (match_token toks (Tok_Int n), Int n)
  | Tok_Bool b -> (match_token toks (Tok_Bool b), Bool b)
  | Tok_ID s -> (match_token toks (Tok_ID s), ID s)
  | Tok_LParen ->
      let toks = match_token toks Tok_LParen in
      let toks, exp = parse_expr toks in
      let toks = match_token toks Tok_RParen in
      (toks, exp)
  | _ -> raise (InvalidInputException("Expected primary expression"))

(* UnaryExpr *)
and parse_unary_expr toks =
  match lookahead toks with
  | Tok_Not ->
      let toks = match_token toks Tok_Not in
      let toks, exp = parse_unary_expr toks in
      (toks, Not(exp))
  | _ -> parse_primary_expr toks

(* PowerExpr *)
and parse_power_expr toks =
  let toks, lhs = parse_unary_expr toks in
  match lookahead toks with
  | Tok_Pow ->
      let toks = match_token toks Tok_Pow in
      let toks, rhs = parse_power_expr toks in
      (toks, Pow(lhs, rhs))
  | _ -> (toks, lhs)

(* MultiplicativeExpr *)
and parse_multiplicative_expr toks =
  let toks, lhs = parse_power_expr toks in
  match lookahead toks with
  | Tok_Mult ->
      let toks = match_token toks Tok_Mult in
      let toks, rhs = parse_multiplicative_expr toks in
      (toks, Mult(lhs, rhs))
  | Tok_Div ->
      let toks = match_token toks Tok_Div in
      let toks, rhs = parse_multiplicative_expr toks in
      (toks, Div(lhs, rhs))
  | _ -> (toks, lhs)

(* AdditiveExpr *)
and parse_additive_expr toks =
  let toks, lhs = parse_multiplicative_expr toks in
  match lookahead toks with
  | Tok_Add ->
      let toks = match_token toks Tok_Add in
      let toks, rhs = parse_additive_expr toks in
      (toks, Add(lhs, rhs))
  | Tok_Sub ->
      let toks = match_token toks Tok_Sub in
      let toks, rhs = parse_additive_expr toks in
      (toks, Sub(lhs, rhs))
  | _ -> (toks, lhs)

(* RelationalExpr *)
and parse_relational_expr toks =
  let toks, lhs = parse_additive_expr toks in
  match lookahead toks with
  | Tok_Greater ->
      let toks = match_token toks Tok_Greater in
      let toks, rhs = parse_relational_expr toks in
      (toks, Greater(lhs, rhs))
  | Tok_Less ->
      let toks = match_token toks Tok_Less in
      let toks, rhs = parse_relational_expr toks in
      (toks, Less(lhs, rhs))
  | Tok_GreaterEqual ->
      let toks = match_token toks Tok_GreaterEqual in
      let toks, rhs = parse_relational_expr toks in
      (toks, GreaterEqual(lhs, rhs))
  | Tok_LessEqual ->
      let toks = match_token toks Tok_LessEqual in
      let toks, rhs = parse_relational_expr toks in
      (toks, LessEqual(lhs, rhs))
  | _ -> (toks, lhs)

(* EqualityExpr *)
and parse_equality_expr toks =
  let toks, lhs = parse_relational_expr toks in
  match lookahead toks with
  | Tok_Equal ->
      let toks = match_token toks Tok_Equal in
      let toks, rhs = parse_equality_expr toks in
      (toks, Equal(lhs, rhs))
  | Tok_NotEqual ->
      let toks = match_token toks Tok_NotEqual in
      let toks, rhs = parse_equality_expr toks in
      (toks, NotEqual(lhs, rhs))
  | _ -> (toks, lhs)

(* AndExpr *)
and parse_and_expr toks =
  let toks, lhs = parse_equality_expr toks in
  match lookahead toks with
  | Tok_And ->
      let toks = match_token toks Tok_And in
      let toks, rhs = parse_and_expr toks in
      (toks, And(lhs, rhs))
  | _ -> (toks, lhs)

(* OrExpr *)
and parse_or_expr toks =
  let toks, lhs = parse_and_expr toks in
  match lookahead toks with
  | Tok_Or ->
      let toks = match_token toks Tok_Or in
      let toks, rhs = parse_or_expr toks in
      (toks, Or(lhs, rhs))
  | _ -> (toks, lhs)

(* Expr *)
and parse_expr toks =
  parse_or_expr toks

let rec parse_stmt_helper (toks:token list) : stmt = 
  if toks = [] then NoOp else
    let next_tok = lookahead toks in
    let toks_after = match_token toks next_tok in
    match next_tok with
    | Tok_Int_Type | Tok_Bool_Type -> 
        let var_id = lookahead toks_after in 
        (match var_id with 
        | Tok_ID str -> 
            let rhs = parse_stmt_helper (match_token toks_after var_id) in 
            (match next_tok with 
            | Tok_Int_Type -> Seq(Declare(Int_Type, str), rhs)
            | Tok_Bool_Type -> Seq(Declare(Bool_Type, str), rhs)
            | _ -> raise (InvalidInputException "Unexpected type declaration"))
        | _ -> raise (InvalidInputException "Type assignment to non-variable"))

    | Tok_ID str -> 
        (match lookahead toks_after with 
        | Tok_Assign -> 
            let expr_to_eval = find_balanced toks_after Tok_Assign Tok_Semi 0 in 
            let after_assign = after toks_after Tok_Semi in  
            Seq(Assign(str, snd (parse_expr expr_to_eval)), parse_stmt_helper after_assign)
        | next -> 
            raise (InvalidInputException "Non-assignment to variable"))

    | Tok_Print -> 
        let expr_to_print = find_balanced toks_after Tok_LParen Tok_RParen 0 in 
        let after_print = cut_from_start_list toks_after ((List.length expr_to_print) + 1) in 
        Seq(Print (snd (parse_expr expr_to_print)), parse_stmt_helper after_print)

    | Tok_If -> 
        let cond = find_balanced toks_after Tok_LParen Tok_RParen 0 in 
        let toks_after = cut_from_start_list toks_after (List.length cond) in 
        let stmt1 = find_balanced toks_after Tok_LBrace Tok_RBrace 0 in 
        let else_branch = cut_from_start_list toks_after (List.length stmt1) in  
        
        if (lookahead else_branch) = Tok_Else then 
          let else_branch = cut_from_start_list else_branch 1 in 
          let new_else_branch = find_balanced else_branch Tok_LBrace Tok_RBrace 0 in 
          let after_else = cut_from_start_list else_branch (List.length new_else_branch) in 
          Seq(If((snd (parse_expr cond)), parse_stmt_helper stmt1, parse_stmt_helper new_else_branch), 
          parse_stmt_helper after_else)
        else Seq(If((snd (parse_expr cond)), parse_stmt_helper stmt1, NoOp), parse_stmt_helper else_branch)

    | Tok_While -> 
        let while_cond = find_balanced toks_after Tok_LParen Tok_RParen 0 in 
        let toks_after = cut_from_start_list toks_after (List.length while_cond) in 
        let stmt = find_balanced toks_after Tok_LBrace Tok_RBrace 0 in 
        let toks_after = cut_from_start_list toks_after (List.length stmt) in 
        Seq(While(snd (parse_expr while_cond), parse_stmt_helper stmt), parse_stmt_helper toks_after)

    | Tok_For -> 
        let for_cond = find_balanced toks_after Tok_LParen Tok_RParen 0 in 
        let toks_after = cut_from_start_list toks_after (List.length for_cond) in 
        let stmt = find_balanced toks_after Tok_LBrace Tok_RBrace 0 in 
        let toks_after = cut_from_start_list toks_after (List.length stmt) in 

        let for_id = find_balanced for_cond Tok_LParen Tok_From 0 in 
        let expr1 = find_balanced for_cond Tok_From Tok_To 0 in 
        let expr2 = find_balanced for_cond Tok_To Tok_RParen 0 in 

        (match for_id with 
        | [] -> raise (InvalidInputException "No variable on for loop")
        | h::t -> 
            (match t with 
            | [] -> raise (InvalidInputException "No variable on for loop")
            | h::t -> 
                (match h with 
                | Tok_ID str -> Seq(For(str, snd (parse_expr expr1), snd (parse_expr expr2), parse_stmt_helper stmt), 
                  parse_stmt_helper toks_after)
                | _ -> raise (InvalidInputException "For loop variable must be an identifier"))))

    | EOF -> NoOp 
    | _ -> parse_stmt_helper toks_after


let rec unused_tokens acc toks =
  match toks with
      | [] -> List.rev acc
      | Tok_Semi :: rest -> unused_tokens (Tok_Semi :: acc) rest
      | Tok_RParen :: rest -> unused_tokens (Tok_RParen :: acc) rest
      | Tok_RBrace :: rest -> unused_tokens (Tok_RBrace :: acc) rest
      | Tok_Equal :: rest -> unused_tokens (Tok_Equal :: acc) rest
      | Tok_NotEqual :: rest -> unused_tokens (Tok_NotEqual :: acc) rest
      | Tok_And :: rest -> unused_tokens (Tok_And :: acc) rest
      | Tok_Or :: rest -> unused_tokens (Tok_Or :: acc) rest
      | Tok_Greater :: rest -> unused_tokens (Tok_Greater :: acc) rest
      | Tok_Less :: rest -> unused_tokens (Tok_Less :: acc) rest
      | Tok_GreaterEqual :: rest -> unused_tokens (Tok_GreaterEqual :: acc) rest
      | Tok_LessEqual :: rest -> unused_tokens (Tok_LessEqual :: acc) rest
      | Tok_Add :: rest -> unused_tokens (Tok_Add :: acc) rest
      | Tok_Sub :: rest -> unused_tokens (Tok_Sub :: acc) rest
      | Tok_Mult :: rest -> unused_tokens (Tok_Mult :: acc) rest
      | Tok_Div :: rest -> unused_tokens (Tok_Div :: acc) rest
      | Tok_Pow :: rest -> unused_tokens (Tok_Pow :: acc) rest
      | _ -> List.rev acc
 
    

let rec parse_stmt (toks:token list) : (token list) * stmt = 
  let ast = parse_stmt_helper toks in 
  let unused = unused_tokens [] toks in 
  (unused, ast)

let parse_main toks : stmt = match toks with 
  | Tok_Int_Type::Tok_Main::t -> 
      let stmt = find_balanced t Tok_LBrace Tok_RBrace 0 in
      if (List.length stmt) + 2 < (List.length t) then raise (InvalidInputException("EOF not after main"))
      else snd (parse_stmt stmt)
  | _ -> raise (InvalidInputException("No Main Function found"))
