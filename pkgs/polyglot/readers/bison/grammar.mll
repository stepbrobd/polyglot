{
open Polyglot
open Lexing

type token =
  | Head of string
  | Symbol of string
  | Action of string
  | Prec of string
  | Empty
  | Bar
  | Stop
  | End

type region = Prologue | Braces of int

type rule =
  { lhs : string
  ; heading : Schema.origin * string
  ; rhs : string list
  ; precedence : string option
  ; midrules : string list
  ; action : string option
  ; origin : Schema.origin
  ; physical : Schema.origin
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

let set_line lexbuf number file =
  match int_of_string_opt number with
  | Some pos_lnum when pos_lnum > 0 ->
    new_line lexbuf;
    let p = lexbuf.lex_curr_p in
    lexbuf.lex_curr_p <- {p with pos_lnum; pos_fname = Option.value file ~default:p.pos_fname}
  | _ -> fail lexbuf "bad line directive"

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

let space = [' ' '\t' '\r']
let id = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let quoted = '\'' ([^ '\\' '\'' '\n'] | '\\' _) + '\''
let filename = '"' ([^ '"' '\n']+ as file) '"'
let string_literal = '"' ([^ '\\' '"' '\n'] | '\\' _)* '"'

let marker = "#line " (['0'-'9']+ as number) (' ' filename)? '\n'
let line_comment = "//" ([^ '\n' '\\'] | '\\' _)*
let literal = quoted | string_literal

rule header tokens aliases = parse
  | "%%" { aliases }
  | "%{" { ignore (code Prologue lexbuf); header tokens aliases lexbuf }
  | '{' { ignore (code (Braces 0) lexbuf); header tokens aliases lexbuf }
  | "/*" { comment lexbuf; header tokens aliases lexbuf }
  | line_comment | literal { advance lexbuf; header tokens aliases lexbuf }
  | marker { set_line lexbuf number file; header tokens aliases lexbuf }
  | '\n' { new_line lexbuf; header tokens aliases lexbuf }
  | "%token" { header true aliases lexbuf }
  | '%' id | ';' { header false aliases lexbuf }
  | (id as key) space+ (['0'-'9']+ space+)? (string_literal as alias) {
      advance lexbuf;
      header tokens (if tokens then (key, alias) :: aliases else aliases) lexbuf
    }
  | eof { fail lexbuf "missing grammar delimiter" }
  | id | _ { header tokens aliases lexbuf }

and next text = parse
  | "%%" | eof { End }
  | space+ { next text lexbuf }
  | line_comment { advance lexbuf; next text lexbuf }
  | '\n' { new_line lexbuf; next text lexbuf }
  | marker { set_line lexbuf number file; next text lexbuf }
  | "/*" { comment lexbuf; next text lexbuf }
  | (id as lhs) space* ':' { Head lhs }
  | (id | literal) as name { advance lexbuf; Symbol name }
  | "%empty" { Empty }
  | "%prec" space+ ((id | literal) as name) { advance lexbuf; Prec name }
  | '|' { Bar }
  | ';' { Stop }
  | '{' {
      let start = lexeme_start_p lexbuf in
      let finish = code (Braces 0) lexbuf in
      lexbuf.lex_start_p <- start;
      Action (String.sub text (start.pos_cnum + 1) (finish - start.pos_cnum - 1) |> String.trim)
    }
  | _ { fail lexbuf ("unexpected grammar token " ^ lexeme lexbuf) }

and comment = parse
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

and initial text = parse
  | "/*" { comment lexbuf; initial text lexbuf }
  | line_comment | literal { advance lexbuf; initial text lexbuf }
  | "%initial-action" {
      let line = (lexeme_start_p lexbuf).pos_lnum in
      let body = initial_body text lexbuf in
      (line, body) :: initial text lexbuf
    }
  | '\n' { new_line lexbuf; initial text lexbuf }
  | eof { [] }
  | _ { initial text lexbuf }

and initial_body text = parse
  | space+ | line_comment { advance lexbuf; initial_body text lexbuf }
  | '\n' { new_line lexbuf; initial_body text lexbuf }
  | "/*" { comment lexbuf; initial_body text lexbuf }
  | '{' {
      let start = lexeme_end lexbuf in
      let stop = code (Braces 0) lexbuf in
      String.trim (String.sub text start (stop - start))
    }
  | eof | _ { fail lexbuf "expected a body for %initial-action" }

{
(* keep offsets and line numbers when matching C outside literals and comments *)
let c_code ?(keep_literals = false) text =
  let buffer = Bytes.of_string text in
  mask keep_literals buffer (from_string text);
  Bytes.to_string buffer

let initial_actions text = initial text (from_string text)

let read ?(require_epilogue = false) ~filename text =
  let lexbuf = from_string text in
  set_filename lexbuf filename;
  let aliases = header false [] lexbuf in
  let canonical s = Option.value ~default:s (List.assoc_opt s aliases) in
  let prelude = String.sub text 0 (lexeme_end lexbuf) in
  (* #line changes logical coordinates but leaves byte offsets intact *)
  let physical_line =
    let lines = Hashtbl.create 256 in
    Hashtbl.add lines 0 1;
    String.iteri (fun i c ->
      if c = '\n' then Hashtbl.add lines (i + 1) (1 + Hashtbl.length lines)) text;
    fun p -> Hashtbl.find lines p.pos_bol
  in
  let span first last =
    let stop = Option.value (String.index_from_opt text last.pos_bol '\n') ~default:(String.length text) in
    String.sub text first.pos_bol (stop - first.pos_bol)
  in
  let finish (lhs, heading) first last parts precedence =
    let column = first.pos_cnum - first.pos_bol + 1 in
    let origin = Schema.origin ~column first.pos_fname first.pos_lnum ~last:last.pos_lnum in
    let physical = Schema.origin ~column filename (physical_line first) ~last:(physical_line last) in
    let lines = span first last in
    let action, parts =
      match parts with
      | [Empty; Action a] -> Some a, []
      | Action a :: rest -> Some a, rest
      | _ -> None, parts
    in
    let rhs = match parts with
      | [Empty] -> []
      | _ -> List.rev_map (function
        | Symbol s -> canonical s
        | Action _ -> "$@"
        | _ -> fail lexbuf "unexpected %empty in a nonempty rule") parts
    in
    let midrules = List.rev parts |> List.filter_map (function Action a -> Some a | _ -> None) in
    { lhs; heading; rhs; precedence = Option.map canonical precedence; midrules; action; origin; physical; lines }
  in
  let rec loop acc head start last parts prec =
    let token = next text lexbuf in
    let here = lexeme_start_p lexbuf in
    let first = Option.value start ~default:here in
    match token with
    | (Symbol _ | Action _ | Empty | Prec _ | Bar) when head = None ->
      fail lexbuf "expected a production"
    | Symbol _ | Action _ | Empty ->
      loop acc head (Some first) (lexeme_end_p lexbuf) (token :: parts) prec
    | Prec p -> loop acc head (Some first) (lexeme_end_p lexbuf) parts (Some p)
    | Head _ | Stop | Bar | End ->
      let acc =
        match head with
        | None -> acc
        | Some label -> finish label (Option.value start ~default:last) last parts prec :: acc
      in
      match token with
      | End -> List.rev acc
      | _ ->
        let head = match token with
          | Head name ->
            let at = Schema.origin here.pos_fname here.pos_lnum in
            Some (name, (at, span here here))
          | Bar -> head
          | _ -> None
        in
        loop acc head None here [] None
  in
  let rules = loop [] None None lexbuf.lex_curr_p [] None in
  if require_epilogue && lexeme lexbuf = "" then fail lexbuf "missing epilogue delimiter";
  let stop = lexeme_end lexbuf in
  let epilogue = String.sub text stop (String.length text - stop) in
  { prelude; rules; epilogue }

module Int_set = Set.Make (Int)

module Shapes = Map.Make (struct
    type t = string * string list * string option

    let compare = compare
  end)

let describe (rule : rule) =
  Printf.sprintf "%s -> %s" rule.lhs (String.concat " " rule.rhs)
;;

type alternative =
  { rule : rule
  ; active : bool
  ; tag : string
  }

let tagger () =
  let counts = Hashtbl.create 32 in
  fun ((_, rhs, precedence) as shape) ->
    let n = 1 + Option.value ~default:0 (Hashtbl.find_opt counts shape) in
    Hashtbl.replace counts shape n;
    let suffix = if n = 1 then [] else [ "#" ^ string_of_int n ] in
    let prec = match precedence with None -> [] | Some p -> ["%prec"; p] in
    String.concat " " (rhs @ prec @ suffix)
;;

let alternatives rules =
  let tag = tagger () in
  let name (rule, active) =
    { rule; active; tag = tag (rule.lhs, rule.rhs, rule.precedence) }
  in
  List.map name rules
;;

let shape (p : Report.production) =
  let normalize s = if Report.is_action s then "$@" else s in
  p.lhs, List.map normalize p.rhs, p.precedence
;;

let report_tags (report : Report.t) =
  let tag = tagger () in
  List.map (fun p -> p, tag (shape p)) report.productions
;;

let signature alt = String.trim (alt.rule.lhs ^ " -> " ^ alt.tag)

let join ?keep (report : Report.t) rules =
  let reachable =
    Report.reachable ?keep report
    |> List.map (fun (p : Report.production) -> p.number)
    |> List.to_seq
    |> Int_set.of_seq
  in
  let named =
    List.filter
      (fun (p : Report.production) -> p.lhs <> "$accept" && not (Report.is_action p.lhs))
      report.productions
  in
  if List.length rules <> List.length named
  then Source.fail "production count differs from the Bison report for %s" report.filename;
  (* Bison moves unused productions to the end of the report. Consume one
     matching occurrence per source rule, including midrule action positions *)
  let add index (p : Report.production) =
    let key = shape p in
    let active = Int_set.mem p.number reachable in
    Shapes.update key (function
      | None -> Some (1, active)
      | Some (n, same) when same = active -> Some (n + 1, active)
      | Some _ -> Source.fail "ambiguous reachability for duplicate %s rules" p.lhs)
      index
  in
  let associate index (rule : rule) =
    let key = rule.lhs, rule.rhs, rule.precedence in
    match Shapes.find_opt key index with
    | Some (n, active) when n > 0 -> Shapes.add key (n - 1, active) index, (rule, active)
    | _ ->
      Source.fail
        "Bison report has no match for %s at %s:%d"
        (describe rule)
        rule.origin.path
        rule.origin.line
  in
  let index = List.fold_left add Shapes.empty named in
  let _, rules = List.fold_left_map associate index rules in
  rules
;;}
