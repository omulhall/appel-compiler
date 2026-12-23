%{
  open Ast
%}

%token EOF
%token <string> ID
%token <int> INT
%token <string> STRING
%token COMMA
%token COLON
%token SEMICOLON
%token LPAREN
%token RPAREN
%token LBRACK
%token RBRACK
%token LBRACE
%token RBRACE
%token DOT
%token PLUS
%token MINUS
%token TIMES
%token DIVIDE
%token EQ
%token NEQ
%token LT
%token LE
%token GT
%token GE
%token AND
%token OR
%token ASSIGN
%token ARRAY
%token IF
%token THEN
%token ELSE
%token WHILE
%token FOR
%token TO
%token DO
%token LET
%token IN
%token END
%token OF
%token BREAK
%token NIL
%token FUNCTION
%token VAR
%token TYPE

%right THEN, ELSE

%nonassoc ASSIGN

%left OR
%left AND

%nonassoc LE
%nonassoc GE
%nonassoc LT
%nonassoc GT
%nonassoc NEQ
%nonassoc EQ

%left MINUS
%left PLUS

%left DIVIDE
%left TIMES

%nonassoc DO, OF

%nonassoc UMINUS

%type <unit> program
(* %type <Ast.exp> exp *)
%start program

%%

let program :=
  | e = exp; EOF; { () }

let dec :=
  | var_dec; { () }
  | typ_dec; { () }
  | func_dec; { () }

let var_dec :=
  | VAR; ID; ASSIGN; exp; { () }
  | VAR; ID; COLON; i = ID; ASSIGN; exp; { () }
  | VAR; ID; COLON; i = INT; ASSIGN; exp; { () }
  | VAR; ID; COLON; STRING; ASSIGN; exp; { () }

let typ_id ==
  | i = ID; { () }
  | i = INT; { () }
  | STRING; { () }

let typ_dec :=
  | TYPE; i = ID; EQ; typ; { () }

let typ :=
  | typ_id; { () }
  | LBRACE; separated_list(COMMA, typ_assign); RBRACE; { () }
  | ARRAY; OF; typ_id; { () }

let typ_assign :=
  | i = ID; COLON; ID; { () }

let field_assign :=
  | i = ID; EQ; e = exp; { () }

let func_dec :=
  | FUNCTION; ID; LPAREN; separated_list(COMMA, typ_assign); RPAREN; EQ; e = exp; { () }
  | FUNCTION; ID; LPAREN; separated_list(COMMA, typ_assign); RPAREN; COLON; typ_id; EQ; e = exp; { () }

let id_subscript :=
  | i = ID; LBRACK; e = exp; RBRACK; { () }

let l_value :=
  | ID; { () }
  | v = l_value; DOT; l_value; { () }
  | id_subscript; { () }

let exp :=
  | LPAREN; exp; RPAREN; { () }
  | v = l_value; { () }
  | v = l_value; ASSIGN; e = exp; { () }
  | LPAREN; exp; SEMICOLON; separated_nonempty_list(SEMICOLON, exp); RPAREN; { () }
  | i = ID; LPAREN; separated_list(COMMA, exp); RPAREN; { () }
  | i = INT; { () }
  | MINUS; exp; %prec UMINUS { () }
  | STRING; { () }
  | NIL; { () }
  | e1 = exp; PLUS; e2 = exp; { () }
  | e1 = exp; MINUS; e2 = exp; { () }
  | e1 = exp; TIMES; e2 = exp; { () }
  | e1 = exp; DIVIDE; e2 = exp; { () }
  | e1 = exp; EQ; e2 = exp; { () }
  | e1 = exp; NEQ; e2 = exp; { () }
  | e1 = exp; LT; e2 = exp; { () }
  | e1 = exp; LE; e2 = exp; { () }
  | e1 = exp; GT; e2 = exp; { () }
  | e1 = exp; GE; e2 = exp; { () }
  | e1 = exp; AND; e2 = exp; { () }
  | e1 = exp; OR; e2 = exp; { () }
  | typ_id; LBRACE; separated_list(COMMA, field_assign); RBRACE; { () }
  | id_subscript; OF; v = exp; { () }
  | IF; e1 = exp; THEN; e2 = exp; ELSE; e3 = exp; { () }
  | IF; e1 = exp; THEN; e2 = exp;  { () }
  | WHILE; e1 = exp; DO; e2 = exp; { () }
  | FOR; i = ID; ASSIGN; e1 = exp; TO; e2 = exp; DO; e3 = exp; { () }
  | BREAK; { () }
  | LET; ds = dec+; IN; separated_list(SEMICOLON, exp); END; { () }
