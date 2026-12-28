open Polyglot
open Polyglot_bison

let path = "src/parse.y"

type t =
  { source : Source.t
  ; version : string
  ; report : Report.t
  ; parser : Grammar.t
  ; rules : (Grammar.rule * bool) list
  ; first : int
  }

let recovery = List.exists (fun k -> k = "error" || k = "ERROR")

let outside (a : Grammar.alternative) =
  if recovery a.rule.rhs
  then Some "parser or lexer error recovery"
  else if not a.active
  then Some "outside the configuration entry point"
  else None
;;

let read dir =
  let source = Source.create dir in
  let version = String.trim (Source.read source "VERSION") in
  if not (Re.execp (Re.Perl.compile_pat {|^[0-9]+\.[0-9]+p[0-9]+$|}) version)
  then Source.fail "invalid OpenNTPD VERSION %S" version;
  let report =
    match Report.read (Filename.concat dir "src/parse.xml") with
    | Ok value -> value
    | Error error -> Source.fail "expected a prepared OpenNTPD release (%s)" error
  in
  if report.filename <> path || report.start <> "grammar"
  then Source.fail "expected an OpenNTPD report for %s starting at grammar" path;
  let text = Source.read source path in
  let parser = Grammar.read ~require_epilogue:true ~filename:path text in
  let keep (p : Report.production) = not (recovery p.rhs) in
  let rules = Grammar.join ~keep report parser.rules in
  let prefix = String.sub text 0 (String.length text - String.length parser.epilogue) in
  let first = List.length (String.split_on_char '\n' prefix) in
  { source; version; report; parser; rules; first }
;;
