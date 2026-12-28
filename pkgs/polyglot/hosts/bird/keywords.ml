open Polyglot
open Polyglot_bison

let path = "obj/conf/keywords.h"

type t =
  { keywords : (string * string * Schema.origin) list
  ; constants : (string * string * string * Schema.origin) list
  }

(* The m4 generator emits both keyword tokens and numeric enum initializers. *)
let read text =
  let text = Polyglot_c.active ~keep_literals:true ~path text in
  let word = Re.Perl.compile_pat {|^\{ "([a-z0-9_]+)", ([A-Z0-9_]+) \},$|} in
  let enum =
    Re.Perl.compile_pat
      {|^\{ "([A-Z0-9_]+)", -\(\((T_ENUM_[A-Z0-9_]+)<<16\) \| ([A-Z0-9_]+)\) \},$|}
  in
  let rec scan line rows words values =
    match rows with
    | [] -> Source.fail "unterminated keyword table in %s" path
    | "{ NULL, -1 } };" :: _ -> { keywords = List.rev words; constants = List.rev values }
    | row :: rest ->
      let next = scan (line + 1) rest in
      let origin = Schema.origin path line in
      if row = "" || String.starts_with ~prefix:"#line " row
      then next words values
      else (
        match Re.exec_opt word row, Re.exec_opt enum row with
        | Some m, _ -> next ((Re.Group.get m 2, Re.Group.get m 1, origin) :: words) values
        | _, Some m ->
          let get = Re.Group.get m in
          next words ((get 1, get 2, get 3, origin) :: values)
        | _ -> Source.fail "%s:%d: unrecognized keyword table entry" path line)
  in
  let rec seek line = function
    | [] -> Source.fail "missing keyword table in %s" path
    | "static const struct keyword keyword_list[] = {" :: rest ->
      scan (line + 1) rest [] []
    | _ :: rest -> seek (line + 1) rest
  in
  seek 1 (List.map String.trim (String.split_on_char '\n' text))
;;

module Tokens = Set.Make (String)

let check terminals table =
  (* Non-keyword <s> tokens come directly from cf_lex_symbol. *)
  let token (s : Report.symbol) =
    match s.tag, s.name with
    | ( Some "s"
      , ("CF_SYM_KNOWN" | "CF_SYM_UNDEFINED" | "CF_SYM_METHOD_BARE" | "CF_SYM_METHOD_ARGS")
      ) -> None
    | Some "s", name -> Some name
    | _ -> None
  in
  let expected = List.filter_map token terminals |> Tokens.of_list in
  let found = List.map (fun (t, _, _) -> t) table.keywords |> Tokens.of_list in
  let require keys message =
    if not (Tokens.is_empty keys)
    then Source.fail "%s: %s %s" path message (String.concat ", " (Tokens.elements keys))
  in
  require (Tokens.diff expected found) "missing spelling for";
  require (Tokens.diff found expected) "no matching Bison terminal for"
;;
