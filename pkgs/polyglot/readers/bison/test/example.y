%token CLI SHOW "show  & <time>"
%token <n> NUM
%left '+'
%precedence NEG
%type <n> sum
%start config

%%
config: entries | CLI command;
command: SHOW;
entries:
  %empty
| entries ';' { trace(); } NUM { $<n>$ = $4; } sum { emit($<n>5, $6); }
;
sum:
  NUM
| '-' sum %prec NEG { $$ = -$2; }
| sum '+' sum { $$ = $1 + $3; }
;
