open Lexing

(* let parse_string input =
  let buff = Lexing.from_string input in
  let rec print_tokens () =
    match Lexer.token buff with
    | Eof -> ()
    | t ->
        print_string (Token.tokenise t);
        print_endline "";
        print_tokens ()
  in
  print_tokens () *)

(* let parse_file file_name =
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
  print_tokens () *)

let parse_file file_name =
  Format.printf "File name: %s\n" file_name;
  Format.print_flush ();
  let file = open_in file_name in
  let buf = Lexing.from_channel file in
  match Parser.program Lexer.token buf with
  | exception Parser.Error ->
      let pos = Lexing.lexeme_start_p buf in
      Format.printf "Error at row: %d, column %d\n" pos.pos_lnum
        (pos.pos_cnum - pos.pos_bol + 1);
      exit 1
  | () -> print_endline "Valid program!"
