let parse_string input =
  let buff = Lexing.from_string input in
  let rec print_tokens () =
    match Lexer.token buff with
    | Eof -> ()
    | t ->
        print_string (Token.tokenise t);
        print_endline "";
        print_tokens ()
  in
  print_tokens ()

let parse_file file_name =
  let file = open_in file_name in
  let buff = Lexing.from_channel file in
  let rec print_tokens () =
    match Lexer.token buff with
    | Eof -> ()
    | t ->
        print_string (Token.tokenise t);
        print_endline "";
        print_tokens ()
  in
  print_tokens ()
