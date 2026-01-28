open TokenTypes
open Re

(*For finding the starting characters*)
let re_list = [
  "^while( )*\\(.*"; "^to .*"; "^from .*"; "^if( )*\\(.*"; "^else( )*\\(*"; "^int .*"; "^bool .*"; "^printf.*";
  "^==.*"; "^!=.*"; "^>=.*"; "^<=.*"; "^\\|\\|.*"; "^&&.*"; "^\\(.*"; "^\\).*"; "^}.*"; "^\\{.*";
  "^=.*"; "^>.*"; "^<.*"; "^!.*"; "^;.*"; "^\\+.*"; "^\\*.*"; "^\\/.*"; "^\\-.*";
  "^true.*"; "^false.*"; "^-?[0-9]+.*"; "^main().*"; "^\\^.*"; "^for( )*\\(.*"; "^[a-zA-Z][a-zA-Z0-9]*"; 
]
(*Handling whitespace and EOF separately*)

(*Method also filters out stuff that isn't variables*)
let rec until_whitespace_helper str idx str_so_far= 
  if idx = String.length(str) then str_so_far else 
    let target = String.make 1 (str.[idx]) in
    let regex = Re.Perl.compile_pat "[a-z]|[A-Z]|[0-9]" in
    if Re.execp regex target then until_whitespace_helper str (idx + 1) (str_so_far ^ target) else str_so_far
  
let until_whitespace str = until_whitespace_helper str 0 ""

let rec find_matching_re str remaining_re idx = 
  match remaining_re with 
    |[] -> -1 (*Should never happen*)
    |h::t -> let regex = Re.Perl.compile_pat h in
            if Re.execp regex str then idx else find_matching_re str t (idx + 1)

(*Returns tok, n_to_cutoff*)
let next_tok str = 
  let matching_re_idx = find_matching_re str re_list 0 in
  match matching_re_idx with 
      |0 -> Tok_While, 5 |1 -> Tok_To, 2 |2 -> Tok_From, 4 |3 -> Tok_If, 2 |4 -> Tok_Else, 4
      |5 -> Tok_Int_Type, 3 |6 -> Tok_Bool_Type, 4 |7 -> Tok_Print, 6 |8 -> Tok_Equal, 2 
      |9 -> Tok_NotEqual, 2 |10 -> Tok_GreaterEqual, 2 |11 -> Tok_LessEqual, 2 |12 -> Tok_Or, 2
      |13 -> Tok_And, 2 |14 -> Tok_LParen, 1 |15 -> Tok_RParen, 1 |16 -> Tok_RBrace, 1 
      |17 -> Tok_LBrace, 1 |18 -> Tok_Assign, 1 |19 -> Tok_Greater, 1 |20 -> Tok_Less, 1 
      |21 -> Tok_Not, 1 |22 -> Tok_Semi, 1 |23 -> Tok_Add, 1 |24 -> Tok_Mult, 1 
      |25 -> Tok_Div, 1 |26 -> Tok_Sub, 1 
      |27 -> (Tok_Bool true), 4 | 28 -> (Tok_Bool false), 5 
      |29 -> let uw = until_whitespace str in
            let as_string = if str.[0] = '-' then "-"^uw else uw in
            (Tok_Int (int_of_string as_string)), String.length(as_string)
      |30 -> Tok_Main, 6
      |31 -> Tok_Pow, 1 
      |32 -> Tok_For, 3
      |33 -> let id = until_whitespace str in 
      (Tok_ID id), String.length(id)
      |_ -> EOF, 1

let cut_from_start str n = String.sub str n ((String.length str) - n)

let rec tokenize_helper (input : string) : token list =
  if input = "" then [EOF] else 
    if input.[0] = ' ' || input.[0] = '\n' then tokenize_helper (cut_from_start input 1) else
      let next_tok_info = next_tok input in 
      let remaining_str = cut_from_start input (snd next_tok_info) in
      (fst next_tok_info) :: (tokenize_helper remaining_str)

let tokenize input = tokenize_helper input
