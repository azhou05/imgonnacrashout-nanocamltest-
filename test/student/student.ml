open TestUtils
open Nanocaml.Lexer
open Nanocaml.Parser
open Nanocaml.Types

module A = Alcotest

let student_test1 _ = A.(check bool) "" true true

let () =
  let open A in
  run
    "Student"
    [
      "student",
      [
      test_case "student_test1" `Quick student_test1;
      ];
    ]
