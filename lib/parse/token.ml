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

let tokenise = function
  | Type -> "Type"
  | Var -> "Var"
  | Function -> "Function"
  | Break -> "Break"
  | Of -> "Of"
  | End -> "End"
  | In -> "In"
  | Nil -> "Nil"
  | Let -> "Let"
  | Do -> "Do"
  | To -> "To"
  | For -> "For"
  | While -> "While"
  | Else -> "Else"
  | Then -> "Then"
  | If -> "If"
  | Array -> "Array"
  | Assign -> "Assign"
  | Or -> "Or"
  | And -> "And"
  | Ge -> "Ge"
  | Gt -> "Gt"
  | Le -> "Le"
  | Lt -> "Lt"
  | Neq -> "Neq"
  | Eq -> "Eq"
  | Divide -> "Divide"
  | Times -> "Times"
  | Minus -> "Minus"
  | Plus -> "Plus"
  | Dot -> "Dot"
  | Lbrace -> "Lbrace"
  | Rbrace -> "Rbrace"
  | Lbrack -> "Lbrack"
  | Rbrack -> "Rbrack"
  | Lparen -> "Lparen"
  | Rparen -> "Rparen"
  | Semicolon -> "Semicolon"
  | Colon -> "Colon"
  | Comma -> "Comma"
  | String str -> "String(" ^ str ^ ")"
  | Int int -> "Int(" ^ string_of_int int ^ ")"
  | Id id -> "Id(" ^ id ^ ")"
  | Eof -> ""
