{
open Parser

(* an action outside this subset has no model *)
exception Unsupported

(* a literal takes the first type of its C list that can represent it. The width of
   long differs between platforms *)
let integer digits suffix =
  let decimal = digits.[0] <> '0' in
  let octal = String.length digits > 1 && not decimal && Char.lowercase_ascii digits.[1] <> 'x' in
  let n =
    match Int64.of_string_opt (if octal then "0o" ^ digits else digits) with
    | Some n when n >= 0L -> n
    | _ -> raise Unsupported
  in
  let typed name = [ LPAREN; LPAREN; TYPE name; RPAREN; INT n; RPAREN ] in
  let narrow = n <= 0xffffffffL in
  match String.lowercase_ascii suffix with
  | "" when n <= 0x7fffffffL || decimal || not narrow -> [ INT n ]
  | "" -> typed "unsigned int"
  | "u" -> typed (if narrow then "unsigned int" else "uint64_t")
  | "ll" -> typed "int64_t"
  | "ull" | "llu" -> typed "uint64_t"
  | _ -> raise Unsupported
}

let space = [' ' '\t' '\r' '\n']+
let word = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let literal = '"' ([^ '\\' '"' '\n'] | '\\' _)* '"' | '\'' ([^ '\\' '\'' '\n'] | '\\' _)+ '\''

rule token identifier = parse
  | space | "//" ([^ '\n'] | '\\' '\r'? '\n')* { token identifier lexbuf }
  | "/*" { comment lexbuf; token identifier lexbuf }
  | literal { [ TEXT ] }
  | "$$" { [ RESULT ] }
  | '$' (['1'-'9'] ['0'-'9']* as n) { [ SLOT (int_of_string n) ] }
  | (['0'-'9']+ | '0' ['x' 'X'] ['0'-'9' 'a'-'f' 'A'-'F']+ as n) (['u' 'U' 'l' 'L']* as suffix)
    { integer n suffix }
  | "if" { [ IF ] }
  | "else" { [ ELSE ] }
  | "sizeof" { [ SIZEOF ] }
  | "while" | "for" | "do" | "switch" | "case" | "default" | "goto"
  | "return" | "break" | "continue" { raise Unsupported }
  | ("struct" | "union" | "enum" as kind) space (word as name) { [ TYPE (kind ^ " " ^ name) ] }
  | word as name { identifier name }
  | "->" { [ ARROW ] }
  | '.' { [ DOT ] }
  | "++" | "--" { [ STEP ] }
  | "&&" { [ AND ] }
  | "||" { [ OR ] }
  | "==" { [ EQ ] }
  | "!=" { [ NE ] }
  | "<=" { [ LE ] }
  | ">=" { [ GE ] }
  | ("<<" | ">>" | ['+' '-' '*' '/' '%' '&' '|' '^']) '=' { [ UPDATE ] }
  | "<<" { [ SHL ] }
  | ">>" { [ SHR ] }
  | '=' { [ ASSIGN ] }
  | '<' { [ LT ] }
  | '>' { [ GT ] }
  | '+' { [ PLUS ] }
  | '-' { [ MINUS ] }
  | '*' { [ STAR ] }
  | '/' { [ SLASH ] }
  | '%' { [ PERCENT ] }
  | '&' { [ BITAND ] }
  | '|' { [ BITOR ] }
  | '^' { [ BITXOR ] }
  | '!' { [ NOT ] }
  | '~' { [ TILDE ] }
  | '?' { [ QUESTION ] }
  | ':' { [ COLON ] }
  | '(' { [ LPAREN ] }
  | ')' { [ RPAREN ] }
  | '{' { [ LBRACE ] }
  | '}' { [ RBRACE ] }
  | '[' { [ LBRACKET ] }
  | ']' { [ RBRACKET ] }
  | ';' { [ SEMI ] }
  | ',' { [ COMMA ] }
  | eof { [ END ] }
  | _ { raise Unsupported }

and comment = parse
  | "*/" { () }
  | eof { raise Unsupported }
  | _ { comment lexbuf }

{
(* object-like macros expand in place, as they do before the C parser runs *)
let rec tokens ~macro ~is_type ?(active = []) text =
  let identifier name =
    match if List.mem name active then None else macro name with
    | Some body -> tokens ~macro ~is_type ~active:(name :: active) body
    | None -> [ (if is_type name then TYPE name else NAME name) ]
  in
  let input = Lexing.from_string text in
  let rec read acc =
    match token identifier input with
    | [ END ] -> List.concat (List.rev acc)
    | found -> read (found :: acc)
  in
  read []

let parse ~macro ~is_type text =
  match tokens ~macro ~is_type text with
  | exception Unsupported -> None
  | found ->
    let rest = ref found in
    let next _ =
      match !rest with
      | [] -> END
      | head :: tail -> rest := tail; head
    in
    (match Parser.action next (Lexing.from_string "") with
     | statements -> Some statements
     | exception Parser.Error -> None)
}
