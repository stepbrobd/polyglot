%{
open Ast
%}

%token <int64> INT
%token <int> SLOT
%token <string> NAME TYPE
%token RESULT TEXT SIZEOF IF ELSE END
%token LPAREN RPAREN LBRACE RBRACE LBRACKET RBRACKET SEMI COMMA
%token ASSIGN UPDATE QUESTION COLON OR AND BITOR BITXOR BITAND EQ NE LT GT LE GE
%token SHL SHR PLUS MINUS STAR SLASH PERCENT NOT TILDE STEP ARROW DOT

%nonassoc THEN
%nonassoc ELSE
%right ASSIGN UPDATE
%right QUESTION COLON
%left OR
%left AND
%left BITOR
%left BITXOR
%left BITAND
%left EQ NE
%left LT GT LE GE
%left SHL SHR
%left PLUS MINUS
%left STAR SLASH PERCENT
%nonassoc UNARY
%left ARROW DOT LBRACKET LPAREN STEP

%start <Ast.statement list> action
%%

action: body = statement* END { body }

statement:
  | SEMI { Block [] }
  | e = expr SEMI { Do e }
  | LBRACE body = statement* RBRACE { Block body }
  | IF LPAREN e = expr RPAREN a = statement %prec THEN { If (e, [ a ], []) }
  | IF LPAREN e = expr RPAREN a = statement ELSE b = statement { If (e, [ a ], [ b ]) }

expr:
  | n = INT { Int n }
  | n = SLOT { Slot n }
  | RESULT { Result }
  | name = NAME { Name name }
  | TEXT+ { Other [] }
  | LPAREN e = expr RPAREN { e }
  | LPAREN t = typename RPAREN e = expr %prec UNARY { Cast (t, e) }
  (* the operand of sizeof is not evaluated *)
  | SIZEOF LPAREN typename RPAREN %prec LPAREN { Other [] }
  | SIZEOF expr %prec UNARY { Other [] }
  | e = expr ARROW field = field | e = expr DOT field = field { Member (e, field) }
  | e = expr LBRACKET index = expr RBRACKET { Other [ e; index ] }
  | f = expr LPAREN args = separated_list(COMMA, expr) RPAREN { Call (f, args) }
  | e = expr STEP { Assign (e, Other [ e ]) }
  | STEP e = expr %prec UNARY { Assign (e, Other [ e ]) }
  | NOT e = expr %prec UNARY { Not e }
  | MINUS e = expr %prec UNARY { Binary (Sub, Int 0L, e) }
  | TILDE e = expr %prec UNARY
  | STAR e = expr %prec UNARY
  | BITAND e = expr %prec UNARY { Other [ e ] }
  | a = expr op = operator b = expr { Binary (op, a, b) }
  | a = expr opaque b = expr { Other [ a; b ] }
  | test = expr QUESTION a = expr COLON b = expr { Choice (test, a, b) }
  | a = expr ASSIGN b = expr { Assign (a, b) }
  | a = expr UPDATE b = expr { Assign (a, Other [ a; b ]) }

%inline operator:
  | PLUS { Add }
  | MINUS { Sub }
  | STAR { Mul }
  | SLASH { Div }
  | SHL { Shl }
  | LT { Lt }
  | LE { Le }
  | GT { Gt }
  | GE { Ge }
  | EQ { Eq }
  | NE { Ne }
  | AND { And }
  | OR { Or }

(* operators without a model keep their operands visible *)
%inline opaque: PERCENT | SHR | BITAND | BITXOR | BITOR { () }

field: name = NAME | name = TYPE { name }

typename:
  | name = TYPE { name }
  | t = typename name = TYPE { t ^ " " ^ name }
  | t = typename STAR { t ^ " *" }
