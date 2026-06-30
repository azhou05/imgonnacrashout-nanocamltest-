  open Types

  let tokenize program =
    let mkcompile s = Re.compile (Re.Perl.re s) in
    let addf_re = mkcompile "^\\+\\." in
    let multf_re = mkcompile "^\\*\\." in
    let add_re = mkcompile "^\\+" in
    let mult_re = mkcompile "^\\*" in
    let lp_re = mkcompile "^\\(" in
    let rp_re = mkcompile "^\\)" in
    let eq_re = mkcompile "^=" in
    let ne_re = mkcompile "^<>" in
    let int_re = mkcompile "^-?[0-9]+" in
    let float_re = mkcompile "^-?[0-9]+\\.[0-9]+" in
    let in_re = mkcompile "^in " in
    let let_re = mkcompile "^let " in
    let if_re = mkcompile "^if " in
    let then_re = mkcompile "^then " in
    let true_re = mkcompile "^true" in
    let false_re = mkcompile "^false" in
    let else_re = mkcompile "^else " in
    let ws_re = mkcompile "^ " in
    let var_re = mkcompile "^[a-zA-Z][a-zA-Z0-9]*" in
    let rec lexer program = 
      if program = "" then [] 
      else if Re.execp addf_re program then
        Tok_Addf::(lexer (String.sub program 2 ((String.length program) - 2)))
      else if Re.execp multf_re program then
        Tok_Multf::(lexer (String.sub program 2 ((String.length program) - 2)))
      else if Re.execp add_re program then
        Tok_Add::(lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp mult_re program then
        Tok_Mult::(lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp eq_re program then
        Tok_Equal::(lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp ne_re program then
        Tok_NotEqual::(lexer (String.sub program 2 ((String.length program) - 2)))
      else if Re.execp if_re program then
        Tok_If::(lexer (String.sub program 2 ((String.length program) - 2)))
      else if Re.execp then_re program then
        Tok_Then::(lexer (String.sub program 4 ((String.length program) - 4)))
      else if Re.execp else_re program then
        Tok_Else::(lexer (String.sub program 4 ((String.length program) - 4)))
      else if Re.execp let_re program then
        Tok_Let::(lexer (String.sub program 3 ((String.length program) - 3)))
      else if Re.execp in_re program then
        Tok_In::(lexer (String.sub program 2 ((String.length program) - 2)))
      else if Re.execp lp_re program then
        Tok_LParen::(lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp rp_re program then
        Tok_RParen::(lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp true_re program then
        Tok_Bool(true)::(lexer (String.sub program 4 ((String.length program) - 4)))
      else if Re.execp false_re program then
        Tok_Bool(false)::(lexer (String.sub program 5 ((String.length program) - 5)))
      else if Re.execp ws_re program then
        (lexer (String.sub program 1 ((String.length program) - 1)))
      else if Re.execp var_re program then
        let var = Re.Group.get (Re.exec var_re program) 0 in
        let var_len = String.length var in
        Tok_ID(var)::(lexer (String.sub program var_len 
                                    ((String.length program) - (var_len))))
      else if Re.execp float_re program then
        let num = Re.Group.get (Re.exec float_re program) 0 in
        let num_len = String.length num in
        Tok_Float(float_of_string num)::(lexer (String.sub program num_len 
                                    ((String.length program) - (num_len))))
      else if Re.execp int_re program then
        let num = Re.Group.get (Re.exec int_re program) 0 in
        let num_len = String.length num in
        Tok_Int(int_of_string num)::(lexer (String.sub program num_len 
                                    ((String.length program) - (num_len))))
      else
        let _ = print_string program in
        failwith "not valid word"
    in lexer program 
