{
  open Parser
  exception SyntaxErr of string
}

let digit = ['0'-'9']
let id = ['a'-'z' 'A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*

rule token = parse
  | "/*" { comment 1 lexbuf }
  | [' ' '\t' ] { token lexbuf }
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | digit+ as n { Parser.INT (int_of_string n) }
  | '"' { read_string (Buffer.create 17) lexbuf }
  | "while" { WHILE }
  | "if" { IF }
  | "else" { ELSE }
  | "then" { THEN }
  | "for" { FOR }
  | "do" { DO }
  | "to" { TO }
  | "of" { OF }
  | "break" { BREAK }
  | "let" {  LET }
  | "in" { IN }
  | "end" { END }
  | "function" { FUNCTION }
  | "var" { VAR }
  | "type" { TYPE }
  | "array" { ARRAY }
  | "nil" { NIL }
  | ":="  { ASSIGN }
  | '=' { EQ }
  | "<>"  { NEQ }
  | '<' { LT }
  | '>' { GT }
  | "<="  { LE }
  | ">="  { GE }
  | '&' { AND }
  | '|' { OR }
  | ',' { COMMA }
  | '{' { LBRACE }
  | '}' { RBRACE }
  | '[' { LBRACK }
  | ']' { RBRACK }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { TIMES }
  | '/' { DIVIDE }
  | '.' { DOT }
  | ':' { COLON }
  | ';' { SEMICOLON }
  | id as id { ID (id) }
  | eof { EOF }
  | _ as c { raise (SyntaxErr (Format.sprintf "Unexpected char: %c" c)) }

and read_string buf = parse
  | '"' { STRING (Buffer.contents buf) }
  | "\\n" {
      Buffer.add_char buf '\n';
      read_string buf lexbuf
    }
  | "\\t" {
      Buffer.add_char buf '\n';
      read_string buf lexbuf
    }
  | "\\\"" {
      Buffer.add_char buf '"';
      read_string buf lexbuf
    }
  | "\\\\" {
      Buffer.add_char buf '\\';
      read_string buf lexbuf
    }
  | "\\^" (['@'-'_'] as c) {
      Buffer.add_char buf (Char.chr (Char.code c - 64));
      read_string buf lexbuf
    }
  | '\\' (digit digit digit as code) {
      let n = int_of_string code in
      if n > 255 then failwith "Invalid ascii escape sequence"
      else (
        Buffer.add_char buf (Char.chr n);
        read_string buf lexbuf
      )
    }
  | eof { raise (SyntaxErr ("String is not terminated"))}
  | _ {
      Buffer.add_string buf (Lexing.lexeme lexbuf);
      read_string buf lexbuf
    }

and comment depth = parse
  | "/*" { comment (depth + 1) lexbuf }
  | "*/" {
      if depth = 1 then token lexbuf
      else comment (depth - 1) lexbuf
    }
  | '\n' { Lexing.new_line lexbuf; comment depth lexbuf }
  | eof { failwith "Unterminated comment" }
  | _ { comment depth lexbuf }
