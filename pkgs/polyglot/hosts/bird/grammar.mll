{
open Polyglot
open Lexing

type token =
  | Head of string
  | Symbol of string
  | Action of string
  | Prec of string
  | Bar
  | Stop
  | End

type rule =
  { lhs : string
  ; rhs : string list
  ; precedence : string option
  ; midrules : string list
  ; action : string option
  ; origin : Schema.origin
  ; lines : string
  }

type t =
  { prelude : string
  ; rules : rule list
  ; epilogue : string
  }

let fail lexbuf message =
  let p = lexbuf.lex_curr_p in
  Source.fail "%s:%d: %s" p.pos_fname p.pos_lnum message
}

let space = [' ' '\t' '\r']
let id = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let quoted = '\'' ([^ '\\' '\'' '\n'] | '\\' _) + '\''
let filename = '"' ([^ '"' '\n']+ as file) '"'
let string_literal = '"' ([^ '\\' '"' '\n'] | '\\' _)* '"'

rule next text = parse
  | space+ | "//" [^'\n']* { next text lexbuf }
  | '\n' { new_line lexbuf; next text lexbuf }
  | "#line " (['0'-'9']+ as number) (' ' filename)? '\n' {
      new_line lexbuf;
      let p = lexbuf.lex_curr_p in
      let line =
        match int_of_string_opt number with
        | Some n when n > 0 -> n
        | _ -> fail lexbuf "bad line directive"
      in
      lexbuf.lex_curr_p <- {p with pos_lnum = line; pos_fname = Option.value file ~default:p.pos_fname};
      next text lexbuf
    }
  | "/*" { comment lexbuf; next text lexbuf }
  | (id as lhs) space* ':' { Head lhs }
  | (id | quoted) as name { Symbol name }
  | "%prec" space+ (id as name) { Prec name }
  | '|' { Bar }
  | ';' { Stop }
  | '{' {
      let start = lexeme_start_p lexbuf in
      let finish = action 0 lexbuf in
      lexbuf.lex_start_p <- start;
      Action (String.sub text (start.pos_cnum + 1) (finish - start.pos_cnum - 1) |> String.trim)
    }
  | eof { End }
  | _ { fail lexbuf ("unexpected grammar token " ^ lexeme lexbuf) }

and comment = parse
  | "*/" { () }
  | '\n' { new_line lexbuf; comment lexbuf }
  | eof { fail lexbuf "unfinished comment" }
  | _ { comment lexbuf }

and action depth = parse
  | "/*" { comment lexbuf; action depth lexbuf }
  | "//" [^'\n']* | quoted | string_literal { action depth lexbuf }
  | '\n' { new_line lexbuf; action depth lexbuf }
  | '{' { action (depth + 1) lexbuf }
  | '}' { if depth = 0 then lexeme_start lexbuf else action (depth - 1) lexbuf }
  | eof | ['\'' '"'] { fail lexbuf "unfinished action or string" }
  | _ { action depth lexbuf }

and initial text = parse
  | "/*" { comment lexbuf; initial text lexbuf }
  | "//" [^'\n']* | quoted | string_literal { initial text lexbuf }
  | "%initial-action" {
      let line = (lexeme_start_p lexbuf).pos_lnum in
      let body = initial_body text lexbuf in
      (line, body) :: initial text lexbuf
    }
  | '\n' { new_line lexbuf; initial text lexbuf }
  | eof { [] }
  | _ { initial text lexbuf }

and initial_body text = parse
  | space+ | "//" [^'\n']* { initial_body text lexbuf }
  | '\n' { new_line lexbuf; initial_body text lexbuf }
  | "/*" { comment lexbuf; initial_body text lexbuf }
  | '{' {
      let start = lexeme_end lexbuf in
      let stop = action 0 lexbuf in
      String.trim (String.sub text start (stop - start))
    }
  | eof | _ { fail lexbuf "expected a body for %initial-action" }

{
let initial_actions text = initial text (from_string text)

let read input =
  let prelude, text, epilogue =
    match Re.all Re.(compile (seq [bol; str "%%"; eol])) input with
    | [ a; b ] ->
      let start = Re.Group.stop a 0 in
      let stop = Re.Group.stop b 0 in
      String.sub input 0 start,
      String.sub input start (Re.Group.start b 0 - start),
      String.sub input stop (String.length input - stop)
    | _ -> Source.fail "expected two grammar delimiters in cf-parse.y"
  in
  let lexbuf = from_string text in
  let directives = Re.Perl.compile_pat {|#line [0-9]+ "([^"]+)"|} in
  Re.all directives prelude
  |> List.iter (fun m -> set_filename lexbuf (Re.Group.get m 1));
  let finish lhs first last parts precedence =
    let column = first.pos_cnum - first.pos_bol + 1 in
    let origin = Schema.origin ~column first.pos_fname first.pos_lnum ~last:last.pos_lnum in
    let lines =
      let stop = Option.value (String.index_from_opt text last.pos_bol '\n') ~default:(String.length text) in
      String.sub text first.pos_bol (stop - first.pos_bol)
    in
    let action, parts =
      match parts with Action a :: rest -> Some a, rest | _ -> None, parts
    in
    let rhs = List.rev_map (function Symbol s -> s | _ -> "$@") parts in
    let midrules = List.rev parts |> List.filter_map (function Action a -> Some a | _ -> None) in
    { lhs; rhs; precedence; midrules; action; origin; lines }
  in
  let rec loop acc lhs start last parts prec =
    let token = next text lexbuf in
    let here = lexeme_start_p lexbuf in
    let first = Option.value start ~default:here in
    match token with
    | Symbol _ | Action _ ->
      loop acc lhs (Some first) (lexeme_end_p lexbuf) (token :: parts) prec
    | Prec p -> loop acc lhs (Some first) (lexeme_end_p lexbuf) parts (Some p)
    | Head _ | Stop | Bar | End ->
      let acc =
        if lhs = "" then acc
        else
          let first = Option.value start ~default:last in
          finish lhs first last parts prec :: acc
      in
      match token with
      | End -> List.rev acc
      | _ ->
        let lhs = match token with Head h -> h | Bar -> lhs | _ -> "" in
        loop acc lhs None here [] None
  in
  let rules = loop [] "" None lexbuf.lex_curr_p [] None in
  { prelude; rules; epilogue }
}
