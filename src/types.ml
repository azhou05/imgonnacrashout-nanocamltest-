(* lexer types *)
exception InvalidInputException of string

type token =
  | Tok_RParen
  | Tok_LParen
  | Tok_Equal
  | Tok_NotEqual
  | Tok_Greater
  | Tok_Less
  | Tok_If
  | Tok_Then
  | Tok_Else
  | Tok_Add
  | Tok_Addf
  | Tok_Mult
  | Tok_Multf
  | Tok_Let
  | Tok_In
  | Tok_Int of int
  | Tok_Bool of bool
  | Tok_Float of float
  | Tok_ID of string
  | Tok_DoubleSemi
  [@@deriving show { with_path = false }]

exception TypeError of string
exception DeclareError of string

type op =
  | Add
  | Addf
  | Mult
  | Multf
  | Equal
  | NotEqual
  [@@deriving show { with_path = false }]

type var = string 
[@@deriving show { with_path = false }]

type expr =
  | Int of int
  | Bool of bool
  | Float of float
  | ID of var
  | Binop of op * expr * expr
  | If of expr * expr * expr
  | Let of var * expr * expr
  [@@deriving show { with_path = false }]

and environment = (var * expr ref) list
  [@@deriving show { with_path = false }]

type expr_parser_result = token list * expr
  [@@deriving show { with_path = false }]

type option_eval_result = expr option
  [@@deriving show { with_path = false }]

type expr_eval_result = expr
  [@@deriving show { with_path = false }]
