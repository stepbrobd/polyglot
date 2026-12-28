{
open Lexing
open Polyglot

type rule = { pattern : string; action : string; origin : Schema.origin }
type t = { text : string; active : string; rules : rule list }

(* quote characters inside Flex patterns are outside C actions *)
let clean buf start stop =
  let code = Bytes.sub_string buf start (stop - start) in
  let active = Polyglot_c.active ~keep_literals:true code in
  Bytes.blit_string active 0 buf start (stop - start);
  String.trim active

let comment buf lexbuf =
  let first = lexeme_start lexbuf in
  Polyglot_c.comment lexbuf;
  ignore (clean buf first (lexeme_end lexbuf))

let column_zero lexbuf =
  let pos = lexeme_start_p lexbuf in
  if pos.pos_bol <> pos.pos_cnum then Polyglot_c.fail lexbuf "expected a Flex rule at column zero"
}

let blank = [' ' '\t' '\r']
let pattern = [^ ' ' '\t' '\r' '\n']+

rule header buf = parse
  | "%%" blank* '\n' { column_zero lexbuf; new_line lexbuf }
  | "/*" { comment buf lexbuf; header buf lexbuf }
  | "%{" {
      let start = lexeme_end lexbuf in
      let stop = Polyglot_c.code Prologue lexbuf in
      ignore (clean buf start stop);
      header buf lexbuf
    }
  | '\n' { new_line lexbuf; header buf lexbuf }
  | eof { Polyglot_c.fail lexbuf "missing Flex rule section" }
  | _ { header buf lexbuf }

and rules buf = parse
  | "%%" blank* '\n' {
      column_zero lexbuf;
      ignore (clean buf (lexeme_end lexbuf) (Bytes.length buf));
      []
    }
  | blank* '\n' { new_line lexbuf; rules buf lexbuf }
  | blank* "/*" { comment buf lexbuf; rules buf lexbuf }
  | pattern as pattern {
      column_zero lexbuf;
      let first = lexeme_start_p lexbuf in
      let action = action buf lexbuf in
      let origin = Schema.origin first.pos_fname first.pos_lnum ~last:lexbuf.lex_curr_p.pos_lnum in
      { pattern; action; origin } :: rules buf lexbuf
    }
  | eof | _ { Polyglot_c.fail lexbuf "unsupported Flex rule" }

and action buf = parse
  | blank+ { action buf lexbuf }
  | '{' {
      let start = lexeme_end lexbuf in
      let stop = Polyglot_c.code (Braces 0) lexbuf in
      clean buf start stop
    }
  | [^ ' ' '\t' '\r' '\n' '{'] [^ '\n']* {
      clean buf (lexeme_start lexbuf) (lexeme_end lexbuf)
    }
  | "" { "" }

{
let read ~path text =
  let input = from_string text in
  set_filename input path;
  let buf = Bytes.of_string text in
  header buf input;
  let rules = rules buf input in
  { text; active = Bytes.to_string buf; rules }
}
