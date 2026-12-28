{
open Lexing

type token =
  { kind : kind
  ; start : position
  ; stop : position
  }

and kind =
  | Text of string
  | Group of char * token list
  | End of string list

let choices tokens =
  let rec parse acc = function
    | [ { kind = Text s; _ } ] when s <> "|" -> Some (List.rev (s :: acc))
    | { kind = Text s; _ } :: { kind = Text "|"; _ } :: rest when s <> "|" ->
      parse (s :: acc) rest
    | _ -> None
  in
  parse [] tokens
;;

let token start lexbuf kind = { kind; start; stop = lexeme_end_p lexbuf }

let error lexbuf message =
  let p = lexeme_start_p lexbuf in
  Polyglot.Source.fail "%s:%d: %s" p.pos_fname p.pos_lnum message
}

let blank = [' ' '\t' '\r']
let word = ['a'-'z' 'A'-'Z' '0'-'9' '-' '_']+
let quoted = '"' ([^ '"' '\\' '\r' '\n'] | '\\' [^ '\r' '\n'])* '"'
let atom = word | '<' word '>' | quoted | '*' | "..." | '|'
let comment = "//" | '#'

rule scan expected rev = parse
  | blank+ { scan expected rev lexbuf }
  | '\n' { new_line lexbuf; scan expected rev lexbuf }
  | comment [^ '\r' '\n']* { scan expected rev lexbuf }
  | ';' (blank* comment ([^ '\r' '\n']* as note))? {
      let flags =
        match note with
        | None -> []
        | Some s -> List.map String.trim (String.split_on_char ',' s)
      in
      let t = token (lexeme_start_p lexbuf) lexbuf (End flags) in
      scan expected (t :: rev) lexbuf
    }
  | ['{' '(' '['] as c {
      let start = lexeme_start_p lexbuf in
      let close = match c with '{' -> '}' | '(' -> ')' | _ -> ']' in
      let body = scan (Some close) [] lexbuf in
      let t = token start lexbuf (Group (c, body)) in
      scan expected (t :: rev) lexbuf
    }
  | ['}' ')' ']'] as c {
      if expected <> Some c then error lexbuf (Printf.sprintf "unexpected %c" c);
      List.rev rev
    }
  | atom as s {
      let t = token (lexeme_start_p lexbuf) lexbuf (Text s) in
      scan expected (t :: rev) lexbuf
    }
  | eof {
      match expected with
      | None -> List.rev rev
      | Some c -> error lexbuf (Printf.sprintf "missing %c" c)
    }
  | _ as c { error lexbuf (Printf.sprintf "unexpected %C" c) }

{
let read path text =
  let lexbuf = from_string text in
  set_filename lexbuf path;
  scan None [] lexbuf
}
