
%token <string> HEAD SYMBOL ACTION PREC
%token EMPTY BAR STOP END

(* each alternative keeps its heading and the start of the delimiter before it *)
%start <((string * Lexing.position)
         * Lexing.position
         * ([ `Symbol of string | `Action of string | `Prec of string | `Empty ]
            * Lexing.position
            * Lexing.position) list) list> productions
%%

productions: STOP* rules = rule* END { List.concat rules }

rule: name = HEAD first = located* rest = alternative* STOP* {
    let heading = name, $startpos(name) in
    (heading, $startpos(name), first)
    :: List.map (fun (at, parts) -> heading, at, parts) rest
  }

alternative: BAR parts = located* { $startpos, parts }

located: part = part { part, $startpos, $endpos }

part:
  | name = SYMBOL { `Symbol name }
  | body = ACTION { `Action body }
  | name = PREC { `Prec name }
  | EMPTY { `Empty }
