open Types

let string_of_token (t : token) : string =
  match t with
  | Tok_RParen -> "Tok_RParen"
  | Tok_Add -> "Tok_Add"
  | Tok_NotEqual -> "Tok_NotEqual"
  | Tok_Mult -> "Tok_Mult"
  | Tok_Less -> "Tok_Less"
  | Tok_LParen -> "Tok_LParen"
  | Tok_Int i -> "Tok_Int(" ^ string_of_int i ^ ")"
  | Tok_Float f -> "Tok_Float(" ^ string_of_float f ^ ")"
  | Tok_If -> "Tok_If"
  | Tok_ID id -> "Tok_ID(\"" ^ id ^ "\")"
  | Tok_Greater -> "Tok_Greater"
  | Tok_Equal -> "Tok_Equal"
  | Tok_Then -> "Tok_Then"
  | Tok_Else -> "Tok_Else"
  | Tok_Bool b -> "Tok_Bool(" ^ string_of_bool b ^ ")"
  | Tok_Let -> "Tok_Let"
  | Tok_In -> "Tok_In"
  | Tok_DoubleSemi -> "Tok_DoubleSemi"

let string_of_list ?(newline = false) (f : 'a -> string) (l : 'a list) : string
    =
  "["
  ^ (String.concat ", " @@ List.map f l)
  ^ "]"
  ^ if newline then "\n" else ""

let rec string_of_expr (e : expr) : string =
  let unparse_two (s : string) (e1 : expr) (e2 : expr) =
    s ^ "(" ^ string_of_expr e1 ^ ", " ^ string_of_expr e2 ^ ")"
  in
  match e with
  | Int n -> "Int " ^ string_of_int n
  | Bool b -> "Bool " ^ string_of_bool b
  | Float f -> "Float " ^ string_of_float f 
  | ID s -> "ID \"" ^ s ^ "\""
  | Binop (Addf, e1, e2) -> unparse_two "Addf" e1 e2
  | Binop (Multf, e1, e2) -> unparse_two "Multf" e1 e2
  | Binop (Add, e1, e2) -> unparse_two "Add" e1 e2
  | Binop (Mult, e1, e2) -> unparse_two "Mult" e1 e2
  | Binop (Equal, e1, e2) -> unparse_two "Equal" e1 e2
  | Binop (NotEqual, e1, e2) -> unparse_two "NotEquals" e1 e2
  | If (e1, e2, e3) ->
      "If(" ^ string_of_expr e1 ^ ", " ^ string_of_expr e2 ^ ", "
      ^ string_of_expr e3 ^ ")"
  | Let (s, e1, e2) ->
      "Let(" ^ s ^ ", " ^ "," ^ string_of_expr e1 ^ ", "
      ^ string_of_expr e2 ^ ")"

(**********************************
 * BEGIN ACTUAL PARSE HELPER CODE *
 **********************************)

let string_of_in_channel (ic : in_channel) : string =
  let lines : string list =
    let try_read () =
      try Some (input_line ic ^ "\n") with End_of_file -> None
    in
    let rec loop acc =
      match try_read () with Some s -> loop (s :: acc) | None -> List.rev acc
    in
    loop []
  in

  List.fold_left (fun a e -> a ^ e) "" @@ lines

let tokenize_from_channel (c : in_channel) : token list =
  Lexer.tokenize @@ string_of_in_channel c

let tokenize_from_file (filename : string) : token list =
  let c = open_in filename in
  let s = tokenize_from_channel c in
  close_in c;
  s
