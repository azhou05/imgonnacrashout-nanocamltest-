open Types
open Utils

(* Provided functions - DO NOT MODIFY *)

(* Matches the next token in the list, throwing an error if it doesn't match the given token *)
let match_token (toks : token list) (tok : token) =
  match toks with
  | [] -> raise (InvalidInputException (string_of_token tok))
  | h :: t when h = tok -> t
  | h :: _ ->
      raise
        (InvalidInputException
           (Printf.sprintf "Expected %s from input %s, got %s"
              (string_of_token tok)
              (string_of_list string_of_token toks)
              (string_of_token h)))

(* Matches a sequence of tokens given as the second list in the order in which they appear, throwing an error if they don't match *)
let match_many (toks : token list) (to_match : token list) =
  List.fold_left match_token toks to_match

(* Return the next token in the token list as an option *)
let lookahead (toks : token list) =
  match toks with [] -> None | h :: t -> Some h

(* Return the token at the nth index in the token list as an option*)
let rec lookahead_many (toks : token list) (n : int) =
  match (toks, n) with
  | h :: _, 0 -> Some h
  | _ :: t, n when n > 0 -> lookahead_many t (n - 1)
  | _ -> None

(* Part 2: Parsing expressions *)

let rec parse_expr toks =
  match lookahead toks with
  (* Parse let expr *)
  | Some Tok_Let -> parse_let_expr toks
  (* Parse if expr *)
  | Some Tok_If -> parse_if_expr toks
  (* Parse anonymous function *)
  (* | Some Tok_Fun -> parse_function_expr toks *)
  (* Parse the rest of the AST *)
  | _ -> parse_equality_expr toks

and parse_let_expr toks =
  let toks = match_token toks Tok_Let in
  match (lookahead toks, lookahead_many toks 1) with
  (* | Some Tok_Rec, Some (Tok_ID s) ->
      let toks = match_token toks Tok_Rec in
      let toks = match_token toks (Tok_ID s) in
      let toks = match_token toks Tok_Equal in
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_In in
      let toks, expr' = parse_expr toks in
      (toks, Let (s, true, expr, expr')) *)
  | Some (Tok_ID s), _ ->
      let toks = match_token toks (Tok_ID s) in
      let toks = match_token toks Tok_Equal in
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_In in
      let toks, expr' = parse_expr toks in
      (toks, Let (s, expr, expr'))
  | _ -> raise (InvalidInputException "parse_let_expr")

(* and parse_function_expr toks =
  let toks = match_token toks Tok_Fun in
  match lookahead toks with
  | Some (Tok_ID s) ->
      let toks = match_token toks (Tok_ID s) in
      let toks = match_token toks Tok_Arrow in
      let toks, expr = parse_expr toks in
      (toks, Fun (s, expr))
  | _ -> raise (InvalidInputException "parse_function_expr") *)

and parse_if_expr toks =
  let toks = match_token toks Tok_If in
  let toks, expr = parse_expr toks in
  let toks = match_token toks Tok_Then in
  let toks, expr' = parse_expr toks in
  let toks = match_token toks Tok_Else in
  let toks, expr'' = parse_expr toks in
  (toks, If (expr, expr', expr''))

(* and parse_or_expr toks =
  let toks, expr = parse_and_expr toks in
  match lookahead toks with
  | Some Tok_Or ->
      let toks = match_token toks Tok_Or in
      let toks, expr' = parse_or_expr toks in
      (toks, Binop (Or, expr, expr'))
  | _ -> (toks, expr) *)

(* and parse_and_expr toks =
  let toks, expr = parse_equality_expr toks in
  match lookahead toks with
  | Some Tok_And ->
      let toks = match_token toks Tok_And in
      let toks, expr' = parse_and_expr toks in
      (toks, Binop (And, expr, expr'))
  | _ -> (toks, expr) *)

and parse_equality_expr toks =
  let toks, expr = parse_additive_expr toks in
  match lookahead toks with
  | Some Tok_Equal ->
      let toks = match_token toks Tok_Equal in
      let toks, expr' = parse_equality_expr toks in
      (toks, Binop (Equal, expr, expr'))
  | Some Tok_NotEqual ->
      let toks = match_token toks Tok_NotEqual in
      let toks, expr' = parse_equality_expr toks in
      (toks, Binop (NotEqual, expr, expr'))
  | _ -> (toks, expr)

(* and parse_relational_expr toks =
  let toks, expr = parse_additive_expr toks in
  match lookahead toks with
  | Some Tok_Less ->
      let toks = match_token toks Tok_Less in
      let toks, expr' = parse_relational_expr toks in
      (toks, Binop (Less, expr, expr'))
  | Some Tok_Greater ->
      let toks = match_token toks Tok_Greater in
      let toks, expr' = parse_relational_expr toks in
      (toks, Binop (Greater, expr, expr'))
  | Some Tok_LessEqual ->
      let toks = match_token toks Tok_LessEqual in
      let toks, expr' = parse_relational_expr toks in
      (toks, Binop (LessEqual, expr, expr'))
  | Some Tok_GreaterEqual ->
      let toks = match_token toks Tok_GreaterEqual in
      let toks, expr' = parse_relational_expr toks in
      (toks, Binop (GreaterEqual, expr, expr'))
  | _ -> (toks, expr) *)

and parse_additive_expr toks =
  let toks, expr = parse_multiplicative_expr toks in
  match lookahead toks with
  | Some Tok_Add ->
      let toks = match_token toks Tok_Add in
      let toks, expr' = parse_additive_expr toks in
      (toks, Binop (Add, expr, expr'))
  | Some Tok_Addf ->
      let toks = match_token toks Tok_Addf in 
      let toks, expr' = parse_additive_expr toks in
      (toks, Binop (Addf, expr, expr'))
  (* | Some Tok_Sub ->
      let toks = match_token toks Tok_Sub in
      let toks, expr' = parse_additive_expr toks in
      (toks, Binop (Sub, expr, expr')) *)
  | _ -> (toks, expr)

and parse_multiplicative_expr toks =
  let toks, expr = parse_primary_expr toks in
  match lookahead toks with
  | Some Tok_Mult ->
      let toks = match_token toks Tok_Mult in
      let toks, expr' = parse_multiplicative_expr toks in
      (toks, Binop (Mult, expr, expr'))
  | Some Tok_Multf ->
    let toks = match_token toks Tok_Multf in 
    let toks, expr' = parse_additive_expr toks in
    (toks, Binop (Multf, expr, expr'))
  (* | Some Tok_Div ->
      let toks = match_token toks Tok_Div in
      let toks, expr' = parse_multiplicative_expr toks in
      (toks, Binop (Div, expr, expr')) *)
  | _ -> (toks, expr)

(* and parse_concat_expr toks =
  let toks, expr = parse_unary_expr toks in
  match lookahead toks with
  | Some Tok_Concat ->
      let toks = match_token toks Tok_Concat in
      let toks, expr' = parse_concat_expr toks in
      (toks, Binop (Concat, expr, expr'))
  | _ -> (toks, expr) *)

(* and parse_unary_expr toks =
  match lookahead toks with
  | Some Tok_Not ->
      let toks = match_token toks Tok_Not in
      let toks, expr = parse_unary_expr toks in
      (toks, Not expr)
  | _ ->
      let toks, expr = parse_app_expr toks in
      (toks, expr) *)

(* and parse_app_expr toks =
  let toks, expr = parse_select_expr toks in
  match lookahead toks with
  (* Parse function call *)
  | Some (Tok_Int _)
  | Some (Tok_Bool _)
  (* | Some (Tok_String _) *)
  | Some (Tok_ID _)
  | Some Tok_LParen ->
      let toks, expr' = parse_primary_expr toks in
      (toks, App (expr, expr'))
  (* Parse OrExpr *)
  | _ -> (toks, expr) *)

(* and parse_select_expr toks =
  let toks, expr = parse_primary_expr toks in
  match lookahead toks with
  | Some Tok_Dot -> (
      let toks = match_token toks Tok_Dot in
      match lookahead toks with
      | Some (Tok_ID id) ->
          let toks, id = (match_token toks (Tok_ID id), id) in
          (toks, Select (Lab id, expr))
      | _ -> raise (InvalidInputException "parse_select_expr"))
  | _ -> (toks, expr) *)

(* and parse_record_expr toks =
  let toks = match_token toks Tok_LCurly in
  let toks, lst = parse_record_body toks [] in
  let toks = match_token toks Tok_RCurly in
  (toks, Record lst) *)

(* and parse_record_body toks acc =
  match lookahead toks with
  | Some (Tok_ID id) -> (
      let toks, id = (match_token toks (Tok_ID id), id) in
      let toks = match_token toks Tok_Equal in
      let toks, expr' = parse_expr toks in
      match lookahead toks with
      | Some Tok_Semi ->
          let toks = match_token toks Tok_Semi in
          parse_record_body toks (acc @ [ (Lab id, expr') ])
      | _ -> (toks, acc @ [ (Lab id, expr') ]))
  | _ -> (toks, []) *)

and parse_primary_expr toks =
  match lookahead toks with
  | Some (Tok_Int i) ->
      let toks = match_token toks (Tok_Int i) in
      (toks, Int i)
  | Some (Tok_Bool b) ->
      let toks = match_token toks (Tok_Bool b) in
      (toks, Bool b)
  | Some (Tok_Float f) ->
      let toks = match_token toks (Tok_Float f) in
      (toks, Float f)
  (* | Some (Tok_String s) ->
      let toks = match_token toks (Tok_String s) in
      (toks, String s) *)
  | Some (Tok_ID id) ->
      let toks = match_token toks (Tok_ID id) in
      (toks, ID id)
  | Some Tok_LParen ->
      let toks = match_token toks Tok_LParen in
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_RParen in
      (toks, expr)
  (* | Some Tok_LCurly -> parse_record_expr toks *)
  | _ -> raise (InvalidInputException "parse_primary_expr")

(* Part 3: Parsing mutop *)

(* let rec parse_mutop toks =
  match lookahead toks with
  (* Top-level definitions *)
  | Some Tok_Def ->
      let toks = match_token toks Tok_Def in
      parse_def_mutop toks
  (* Nada *)
  | Some Tok_DoubleSemi ->
      let toks = match_token toks Tok_DoubleSemi in
      (toks, NoOp)
  (* Expressions *)
  | _ ->
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_DoubleSemi in
      (toks, Expr expr) *)

(* and parse_def_mutop toks =
  match lookahead toks with
  | Some (Tok_ID s) ->
      let toks = match_token toks (Tok_ID s) in
      let toks = match_token toks Tok_Equal in
      let toks, expr = parse_expr toks in
      let toks = match_token toks Tok_DoubleSemi in
      (toks, Def (s, expr))
  | _ -> raise (InvalidInputException "parse_def_mutop") *)
