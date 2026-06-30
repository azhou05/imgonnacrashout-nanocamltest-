open Types

(* Adds mapping [x:v] to environment [env] *)
let extend env x v = (x, ref v) :: env

(* Returns [v] if [x:v] is a mapping in [env]; uses the
   most recent if multiple mappings for [x] are present *)
let rec lookup env x =
  match env with
  | [] -> raise (DeclareError ("Unbound variable " ^ x))
  | (var, value) :: t -> if x = var then !value else lookup t x

(* Part 1: Evaluating expressions *)

(* Evaluates nanocaml expression [e] in environment [env],
   returning an expression, or throwing an exception on error *)
let rec eval_expr env e =
  (* Evaluate operations *)
  let int_op op x y =
    match (eval_expr env x, eval_expr env y) with
    | Int x, Int y -> op x y
    | _ -> raise (TypeError "Expected type int")
  and float_op op x y =
    match (eval_expr env x, eval_expr env y) with
    | Float x, Float y -> op x y
    | _ -> raise (TypeError "Expected type int")
  and bool_op op x y =
    match (eval_expr env x, eval_expr env y) with
    | Bool x, Bool y -> op x y
    | _ -> raise (TypeError "Expected type bool")
  and eq_op x y =
    match (eval_expr env x, eval_expr env y) with
    | Int x, Int y -> x = y
    | Bool x, Bool y -> x = y
    | Float x, Float y -> x = y
    | _ -> raise (TypeError "Cannot compare types")
  in

  match e with
  | Int x -> Int x
  | Bool x -> Bool x
  | Float f -> Float f
  | ID x -> lookup env x
  | Binop (Add, x, y) -> Int (int_op ( + ) x y)
  | Binop (Mult, x, y) -> Int (int_op ( * ) x y)
  | Binop (Addf, x, y) -> Float (float_op ( +. ) x y)
  | Binop (Multf, x, y) -> Float (float_op ( *. ) x y)
  | Binop (Equal, x, y) -> Bool (eq_op x y)
  | Binop (NotEqual, x, y) -> Bool (not (eq_op x y))
  (* Evaluate if expressions *)
  | If (x, y, z) -> (
      match eval_expr env x with
      | Bool true -> eval_expr env y
      | Bool false -> eval_expr env z
      | _ -> raise (TypeError "Expected type bool"))
  (* Evaluate Let expressions *)
  | Let (x, e1, e2) ->
      let env' =
          let v1 = eval_expr env e1 in
          extend env x v1
      in
      eval_expr env' e2
