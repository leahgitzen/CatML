%{
open Lang
%}

%token <int> INT
%token <string> ID
%token TRUE
%token FALSE
%token TIMES
%token PLUS
%token LPAREN
%token RPAREN
%token COMMA
%token ARROW
%token LET
%token EQUALS
%token IN
%token IF
%token THEN
%token ELSE
%token AND
%token OR
%token NOT
%token FUN
%token REC
%token FIRST
%token SECOND
%token FIX
%token DOT
%token EOF

%nonassoc IN
%nonassoc ELSE
%nonassoc ARROW
%nonassoc NOT
%right OR
%right AND
%left EQUALS
%left PLUS
%left TIMES

%start <Lang.expr> prog

%%

prog:
  | e = expr; EOF { e }
  ;

expr:
  | e = app { e }
  | e1 = expr; OR;     e2 = expr { Or (e1, e2) }
  | e1 = expr; AND;    e2 = expr { And (e1, e2) }
  | NOT; e = expr                { Not e }
  | e1 = expr; EQUALS; e2 = expr { Equal (e1, e2) }
  | e1 = expr; TIMES;  e2 = expr { Mult(e1, e2) }
  | e1 = expr; PLUS;   e2 = expr { Plus(e1, e2) }
  | LET; x = ID; EQUALS; e1 = expr; IN; e2 = expr   { Let (x, e1, e2) }
  | IF; e1 = expr; THEN; e2 = expr; ELSE; e3 = expr { If (e1, e2, e3) }
  | FUN; x = ID; ARROW; e = expr          { Fun (x, e) }
  | REC; f = ID; x = ID; ARROW; e = expr  { Rec (f, x, e) }
  | FIX; f = ID; DOT; x = ID; ARROW; e = expr { Rec (f, x, e) }
  ;

app:
  | f = app; a = atom { App(f, a) }
  | a = atom { a } ;

atom:
  |i   = INT { Int i }
  |x   = ID  { Var x }
  |TRUE       { Bool true }
  |FALSE      { Bool false }
  |FIRST; a = atom { First(a) }
  |SECOND; a = atom { Second(a) }
  |LPAREN; e = expr; RPAREN { e }
  |LPAREN; e1 = expr; COMMA; e2 = expr; RPAREN { Pair(e1, e2) }