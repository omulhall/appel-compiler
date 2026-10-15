{
  open Token
}

let digit = ['0'-'9']
(* let string = ['"' [_] '"'] *)
let id = ['a'-'z'] | ['a'-'z' '0'-'9']

rule token = parse
  | "/*" [^ '\n']* "*/" { token lexbuf }
  | [' ' '\t' '\n' ] { token lexbuf }
  | digit+ as digit { Int (int_of_string digit) }
  (* | string { String } *)

  | "while" { While }
  | "if" { If }
  | "else" { Else }
  | "then" { Then }
  | "for" { For }
  | "do" { Do }
  | "to" { To }
  | "of" { Of }
  | "break" { Break }
  | "let" {  Let }
  | "in" { In }
  | "end" { End }
  | "function" { Function }
  | "var" { Var }
  | "type" { Type }
  | "array" { Array }
  | "nil" { Nil }

  | ":="  { Assign }
  | '=' { Eq }
  | "<>"  { Neq }
  | '<' { Lt }
  | '>' { Gt }
  | "<="  { Le }
  | ">="  { Ge }
  | '&' { And }
  | '|' { Or }
  | ',' { Comma }
  | '{' { Lbrace }
  | '}' { Rbrace }
  | '[' { Lbrack }
  | ']' { Rbrack }
  | '(' { Lparen }
  | ')' { Rparen }
  | '+' { Plus }
  | '-' { Minus }
  | '*' { Times }
  | '/' { Divide }
  | '.' { Dot }
  | ':' { Colon }
  | ';' { Semicolon }

  | id* as id { Id (id) }

  | eof { Eof }
  | _ as c { Format.printf "Unrecognised character %c\n" c; token lexbuf}
