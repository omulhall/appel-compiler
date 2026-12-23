type t =
  | Type
  | Var
  | Function
  | Break
  | Of
  | End
  | In
  | Nil
  | Let
  | Do
  | To
  | For
  | While
  | Else
  | Then
  | If
  | Array
  | Assign
  | Or
  | And
  | Ge
  | Gt
  | Le
  | Lt
  | Neq
  | Eq
  | Divide
  | Times
  | Minus
  | Plus
  | Dot
  | Lbrace
  | Rbrace
  | Lbrack
  | Rbrack
  | Lparen
  | Rparen
  | Semicolon
  | Colon
  | Comma
  | String of string
  | Int of int
  | Id of string
  | Eof

type program = Program of t list

val tokenise : t -> string
