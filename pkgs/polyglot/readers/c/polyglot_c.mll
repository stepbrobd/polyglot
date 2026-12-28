{
open Lexing

type region = Prologue | Braces of int

let fail lexbuf message =
  let p = lexbuf.lex_curr_p in
  Polyglot.Source.fail "%s:%d: %s" p.pos_fname p.pos_lnum message

(* an escaped newline can occur inside a single C token *)
let advance lexbuf =
  let start = lexeme_start lexbuf in
  String.iteri (fun i c ->
    if c = '\n' then
      let p = lexbuf.lex_curr_p in
      lexbuf.lex_curr_p <- {p with pos_bol = start + i + 1; pos_lnum = p.pos_lnum + 1})
    (lexeme lexbuf)
let hide buffer first last =
  for i = first to last - 1 do
    if Bytes.get buffer i <> '\n' then Bytes.set buffer i ' '
  done
}

let quoted = '\'' ([^ '\\' '\'' '\n'] | '\\' _) + '\''
let string_literal = '"' ([^ '\\' '"' '\n'] | '\\' _)* '"'

let line_comment = "//" ([^ '\n'] | '\\' '\r'? '\n')*
let literal = quoted | string_literal

rule comment = parse
  | "*/" { () }
  | '\n' { new_line lexbuf; comment lexbuf }
  | eof { fail lexbuf "unfinished comment" }
  | _ { comment lexbuf }

and code region = parse
  | "/*" { comment lexbuf; code region lexbuf }
  | line_comment | literal { advance lexbuf; code region lexbuf }
  | '\n' { new_line lexbuf; code region lexbuf }
  | '{' { code (match region with Braces n -> Braces (n+1) | Prologue -> region) lexbuf }
  | '}' {
      match region with
      | Braces 0 -> lexeme_start lexbuf
      | Braces n -> code (Braces (n-1)) lexbuf
      | Prologue -> code region lexbuf
    }
  | "%}" {
      if region = Prologue then lexeme_start lexbuf
      else fail lexbuf "unexpected end of prologue"
    }
  | eof | ['\'' '"'] { fail lexbuf "unfinished C code or string" }
  | _ { code region lexbuf }

and mask keep_literals buffer = parse
  | "/*" {
      let start = lexeme_start lexbuf in
      comment lexbuf;
      hide buffer start (lexeme_end lexbuf);
      mask keep_literals buffer lexbuf
    }
  | line_comment {
      hide buffer (lexeme_start lexbuf) (lexeme_end lexbuf);
      advance lexbuf;
      mask keep_literals buffer lexbuf
    }
  | literal {
      if not keep_literals then hide buffer (lexeme_start lexbuf) (lexeme_end lexbuf);
      advance lexbuf;
      mask keep_literals buffer lexbuf
    }
  | '\n' { new_line lexbuf; mask keep_literals buffer lexbuf }
  | ['\'' '"'] { fail lexbuf "unfinished C literal" }
  | eof { () }
  | _ { mask keep_literals buffer lexbuf }

{
(* keep offsets and line numbers when matching C outside literals and comments *)
let active ?(keep_literals = false) ?(path = "") text =
  let input = from_string text in
  set_filename input path;
  let buffer = Bytes.of_string text in
  mask keep_literals buffer input;
  Bytes.to_string buffer

let normalize s =
    String.map (function '\t' -> ' ' | c -> c) s
    |> String.split_on_char ' ' |> List.filter (( <> ) "") |> String.concat " "

(* a simple declaration belongs to one named struct, never to its neighbor *)
let select_member ~path text =
  let lines = active ~path text |> String.split_on_char '\n' |> List.map normalize in
  let unique label = function
    | [ index ] -> index
    | [] -> Polyglot.Source.fail "missing declaration in %s %s" path label
    | _ -> Polyglot.Source.fail "ambiguous declaration in %s %s" path label
  in
  fun structure label select ->
    let name = "struct " ^ structure in
    let start =
      List.filter_mapi
        (fun i s -> if s = name || s = name ^ " {" then Some i else None)
        lines
      |> unique name
    in
    let step n = function '{' -> n + 1 | '}' -> n - 1 | _ -> n in
    let rec fields line depth found = function
      | [] -> Polyglot.Source.fail "unterminated %s in %s" name path
      | s :: tail ->
        let found =
          if depth <> 1 then found
          else match select s with
            | None -> found
            | Some value -> (value, line) :: found
        in
        let level = String.fold_left step depth s in
        if depth > 0 && level = 0 then unique (name ^ " " ^ label) found
        else fields (line + 1) level found tail
    in
    let value, last = fields (start + 1) 0 [] (List.drop start lines) in
    value, Polyglot.Schema.origin path (start + 1) ~last

let member ~path text =
  let select = select_member ~path text in
  fun structure declaration ->
    let declaration = normalize declaration in
    snd (select structure declaration (fun s -> if s = declaration then Some () else None))
}
