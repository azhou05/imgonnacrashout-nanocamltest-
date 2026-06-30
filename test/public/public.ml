open TestUtils
open Nanocaml.Types

let test_expr_let_if =  (
  "let sanity = if 1 = 1 then true else false in sanity",
  ([], Let ("sanity", 
    If (Binop (Equal, (Int 1), (Int 1)), (Bool true), 
      (Bool false)), 
    ID "sanity")),
  Bool true
)

let test_expr_nested_let =  (
  "let a = 1 in let b = 2 in let c = 3 in let d = 4 in let e = 5 in let f = 6 in let g = 7 in let h = 8 in let i = 9 in let j = 10 in a+b+c+d+e+f+g+h",
  ([], Let ("a", (Int 1),
   Let ("b", (Int 2), Let ("c", (Int 3),
     Let ("d", (Int 4),
      Let ("e", (Int 5),
       Let ("f", (Int 6),
        Let ("g", (Int 7),
         Let ("h", (Int 8),
          Let ("i", (Int 9),
           Let ("j", (Int 10),
            Binop (Add, ID "a",
             Binop (Add, ID "b",
              Binop (Add, ID "c",
               Binop (Add, ID "d",
                Binop (Add, ID "e",
                 Binop (Add, ID "f", Binop (Add, ID "g", ID "h")))))))))))))))))),
  Int 36
)
  
let test_expr_simple_equal = (
  "1 = 1",
  ([], Binop (Equal, (Int 1), (Int 1))),
  Bool true
)
 
let test_expr_simple_mult = (
  "5 * 3",
  ([], Binop (Mult, (Int 5), (Int 3))),
  Int 15
)

let test_expr_simple_sum = (
  "1 + 2",
  ([], Binop (Add, (Int 1), (Int 2))),
  Int 3
)

let test_expr_single_float = (
  "3.14",
  ([], (Float 3.14)),
  Float 3.14
)
 
let test_expr_simple_addf = (
  "1.5 +. 2.5",
  ([], Binop (Addf, (Float 1.5), (Float 2.5))),
  Float 4.
)
 
let test_expr_simple_multf = (
  "2.0 *. 3.0",
  ([], Binop (Multf, (Float 2.0), (Float 3.0))),
  Float 6.
)
 
let test_expr_neg_float = (
  "(-2.5)",
  ([], (Float (-2.5))),
  Float (-2.5)
)
 
let test_expr_single_bool = (
  "false",
  ([], (Bool false)),
  Bool false
 )
 
let test_expr_single_if = (
  "if 1 = 2 then false else true",
  ([], If (Binop (Equal, (Int 1), (Int 2)), (Bool false), (Bool true))),
  Bool true
)

let test_expr_single_let = (
  "let x = 42 in x",
  ([], Let ("x", (Int 42), ID "x")),
  Int 42
)

let test_expr_single_notequal = (
  "1 <> 2",
  ([], Binop (NotEqual, (Int 1), (Int 2))),
  Bool true
)

let test_expr_single_number = (
  "42",
  ([], (Int 42)),
  Int 42
 )


let () =
  let open A in
  run
    "Public"
    [
      "public",
      [
  (* Parser tests *)
  test_case "public_parser_expr_let_if" `Quick (run_test_expr ~mode:Parser test_expr_let_if);
  test_case "public_parser_expr_nested_let" `Quick (run_test_expr ~mode:Parser test_expr_nested_let);
  test_case "public_parser_expr_simple_equal" `Quick (run_test_expr ~mode:Parser test_expr_simple_equal);
  test_case "public_parser_expr_simple_mult" `Quick (run_test_expr ~mode:Parser test_expr_simple_mult);
  test_case "public_parser_expr_simple_sum" `Quick (run_test_expr ~mode:Parser test_expr_simple_sum);
  test_case "public_parser_expr_single_float" `Quick (run_test_expr ~mode:Parser test_expr_single_float);
  test_case "public_parser_expr_simple_addf" `Quick (run_test_expr ~mode:Parser test_expr_simple_addf);
  test_case "public_parser_expr_simple_multf" `Quick (run_test_expr ~mode:Parser test_expr_simple_multf);
  test_case "public_parser_expr_neg_float" `Quick (run_test_expr ~mode:Parser test_expr_neg_float);
  test_case "public_parser_expr_single_bool" `Quick (run_test_expr ~mode:Parser test_expr_single_bool);
  test_case "public_parser_expr_single_if" `Quick (run_test_expr ~mode:Parser test_expr_single_if);
  test_case "public_parser_expr_single_let" `Quick (run_test_expr ~mode:Parser test_expr_single_let);
  test_case "public_parser_expr_single_notequal" `Quick (run_test_expr ~mode:Parser test_expr_single_notequal);
  test_case "public_parser_expr_single_number" `Quick (run_test_expr ~mode:Parser test_expr_single_number);
      ];
    ]
