open Polyglot
open Polyglot_flex

type t =
  { source : Polyglot_flex.t
  ; punctuation : Re.re
  ; operators : (string * string * Schema.origin) list
  ; text : Schema.text option
  }

(* only strings and comments hide a brace or separator. An included file could contain
   anything, and an unterminated string or comment would reach past the text *)
let native (source : Polyglot_flex.t) =
  let enter = Re.Perl.compile_pat {|\b(?:BEGIN|yy_push_state)\(([A-Z]+)\)|} in
  let hidden = Re.Perl.compile_pat "^<[A-Z,]*(?:QUOTED|COMMENT|CCOMM)" in
  let transition r =
    match Re.all enter (Polyglot_c.active r.action) with
    | [] when Re.execp hidden r.pattern -> [ r.pattern, "" ]
    | states -> List.map (fun m -> r.pattern, Re.Group.get m 1) states
  in
  if
    String.includes ~affix:"\nWHITE [ \\t]\n" source.active
    && List.sort compare (List.concat_map transition source.rules)
       = List.sort
           compare
           [ {|^{WHITE}*include{WHITE}*\"|}, "INCLUDE"
           ; {|<INCLUDE>[^"\n]+["]{WHITE}*;|}, "INITIAL"
           ; {|[']|}, "APOSTROPHED"
           ; {|<APOSTROPHED>[']|}, "INITIAL"
           ; {|["]|}, "QUOTED"
           ; {|<QUOTED>["]|}, "INITIAL"
           ; {|<QUOTED>\n|}, ""
           ; "<QUOTED><<EOF>>", ""
           ; "<QUOTED>.", ""
           ; "#", "COMMENT"
           ; {|<COMMENT>\n|}, "INITIAL"
           ; "<COMMENT>.", ""
           ; "<INITIAL,COMMENT><<EOF>>", ""
           ; {|\/\*|}, "CCOMM"
           ; {|<CCOMM>\*\/|}, "INITIAL"
           ; {|<CCOMM>\n|}, ""
           ; {|<CCOMM>\/\*|}, ""
           ; "<CCOMM><<EOF>>", ""
           ; "<CCOMM>.", ""
           ; {|<CLI>(.|\n)|}, "INITIAL"
           ]
  then
    Some
      { Schema.string = "\"[^\"\n]*\""
      ; comment = "#[^\n]*\n|/[*]([^*]|[*]+[^*/])*[*]+/"
      ; stop = "[\"#]|/[*]|include[ \t]*\""
      ; word = None
      ; terminator = None
      }
  else None
;;

let read text =
  let source = Polyglot_flex.read ~path:Build.lexer_path text in
  let patterns = List.map (fun r -> r.pattern) source.rules in
  if List.length patterns <> List.length (List.sort_uniq String.compare patterns)
  then Source.fail "duplicate BIRD lexer pattern";
  let reserved = Re.Perl.compile_pat {|\b(?:INVALID_TOKEN|CLI_MARKER|END)\b|} in
  let special r =
    let code = Polyglot_c.active r.action in
    if Re.execp reserved code then Some (r.pattern, Build.compact code) else None
  in
  if
    List.filter_map special source.rules
    <> [ {|<CLI>(.|\n)|}, "BEGIN(INITIAL);returnCLI_MARKER;"
       ; "<INITIAL,COMMENT><<EOF>>", "if(check_eof())returnEND;"
       ]
  then Source.fail "unexpected BIRD lexer dispatch for a reserved terminal";
  let chars =
    List.filter (fun r -> Build.compact r.action = "returnyytext[0];") source.rules
    |> Build.unique "BIRD punctuation rule"
  in
  if
    not
      (String.starts_with ~prefix:"[" chars.pattern
       && String.ends_with ~suffix:"]" chars.pattern)
  then Source.fail "expected a character class for BIRD punctuation";
  let punctuation = Re.Perl.compile_pat chars.pattern in
  let literal = Re.Perl.compile_pat {|^(?:\\[^[:alnum:][:space:]])+$|} in
  let keyword = Re.Perl.compile_pat {|^[A-Za-z]+:$|} in
  let direct = Re.Perl.compile_pat {|^return\s+([A-Z_0-9]+)\s*;$|} in
  let read r =
    match Re.exec_opt direct r.action with
    | None -> None
    | Some m ->
      let name = Re.Group.get m 1 in
      let raw = r.pattern in
      let fixed word = Some (name, word, r.origin) in
      if Re.execp literal raw
      then (
        (* a single character can be shadowed by the earlier catch-all rule *)
        if String.length raw = 2
        then Source.fail "ambiguous BIRD punctuation %S for %s" raw name;
        fixed (String.init (String.length raw / 2) (fun i -> raw.[(2 * i) + 1])))
      else if Re.execp keyword raw
      then fixed raw
      else Source.fail "unsupported BIRD pattern %S returning %s" raw name
  in
  { source
  ; punctuation
  ; operators = List.filter_map read source.rules
  ; text = native source
  }
;;

let implication lexer =
  lexer.operators
  |> List.filter_map (function
    | "IMP", "->", at -> Some at
    | _ -> None)
  |> Build.unique "function return arrow"
;;
