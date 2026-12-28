open Polyglot
open Lexer

type scope =
  | Named
  | Options
  | View
  | Zone of string
  | Nested of string

let id = function
  | Named -> "named"
  | Options -> "options"
  | View -> "view"
  | Zone kind -> "zone." ^ kind
  | Nested path -> path
;;

let path = function
  | Named | Options | View | Nested _ -> "doc/misc/options"
  | Zone kind -> "doc/misc/" ^ kind ^ ".zoneopt"
;;

type shape =
  | Atom of string
  | Choices of string list
  | Address_match_list
  | Complex

type 'a row =
  { name : string
  ; body : 'a list
  ; text : string
  ; syntax : string
  ; flags : string list
  ; origin : Schema.origin
  }

let keyword s =
  String.for_all
    (function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> true
      | _ -> false)
    s
;;

let zones source =
  let path = "doc/misc/Makefile.am" in
  let suffix = ".zoneopt" in
  let filename file =
    if String.ends_with ~suffix file
    then (
      let kind = String.sub file 0 (String.length file - String.length suffix) in
      if kind = "" || not (keyword kind)
      then Source.fail "%s: invalid zone export %s" path file;
      Some kind)
    else None
  in
  let kinds =
    Source.read source path
    |> String.map (function
      | '\n' | '\t' | '\r' | '\\' -> ' '
      | c -> c)
    |> String.split_on_char ' '
    |> List.filter_map filename
  in
  if List.length kinds <> List.length (List.sort_uniq String.compare kinds)
  then Source.fail "%s: duplicate BIND zone export" path;
  kinds
;;

let shape token =
  let rec choices acc = function
    | [ { kind = Text s; _ } ] when s <> "|" -> Choices (List.rev (s :: acc))
    | { kind = Text s; _ } :: { kind = Text "|"; _ } :: rest when s <> "|" ->
      choices (s :: acc) rest
    | _ -> Complex
  in
  match token.kind with
  | Text s -> Atom s
  | Group ('(', body) -> choices [] body
  | Group
      ( '{'
      , [ { kind = Text "<address_match_element>"; _ }
        ; { kind = End []; _ }
        ; { kind = Text "..."; _ }
        ] ) -> Address_match_list
  | _ -> Complex
;;

(* map children have their own rows. A list ends in an ellipsis. *)
let is_map tokens =
  match List.rev tokens with
  | [] | { kind = End _; _ } :: _ -> true
  | _ -> false
;;

let rec signature tokens =
  let token t =
    match t.kind with
    | Text s -> s
    | End [] -> ";"
    | End _ ->
      Source.fail "%s:%d: unexpected item flags" t.start.pos_fname t.start.pos_lnum
    | Group ('{', body) when is_map body -> "{ ... }"
    | Group (c, body) ->
      let close =
        match c with
        | '(' -> ')'
        | '[' -> ']'
        | _ -> '}'
      in
      Printf.sprintf "%c %s %c" c (signature body) close
  in
  String.concat " " (List.map token tokens)
;;

let syntax text = signature (Lexer.read "BIND descriptor" text)

let described ~origin ~name ~flags ~syntax =
  let body = List.map shape (Lexer.read origin.Schema.path syntax) in
  { name; body; text = syntax; syntax; flags; origin }
;;

(* only balanced groups span lines in cfg_test output *)
let rows path source tokens =
  let rec next acc = function
    | [] -> List.rev acc
    | { kind = Text name; start; _ } :: rest when keyword name ->
      let rec finish last body = function
        | { kind = End flags; stop; _ } :: rest when stop.pos_lnum = last ->
          let text = String.sub source start.pos_cnum (stop.pos_cnum - start.pos_cnum) in
          let origin = Schema.origin ~last path start.pos_lnum in
          let body = List.rev body in
          let row = { name; body; text; syntax = signature body; flags; origin } in
          next (row :: acc) rest
        | t :: rest when t.start.pos_lnum = last ->
          finish t.stop.pos_lnum (t :: body) rest
        | _ -> Source.fail "%s:%d: missing semicolon after %s" path last name
      in
      finish start.pos_lnum [] rest
    | t :: _ -> Source.fail "%s:%d: expected a declaration name" path t.start.pos_lnum
  in
  next [] tokens
;;

let lookup path label name rows =
  match List.filter (fun row -> row.name = name) rows with
  | [ row ] -> row
  | [] -> Source.fail "%s: missing %s" path label
  | row :: _ -> Source.fail "%s:%d: ambiguous %s" path row.origin.line label
;;

let find scope name = lookup (path scope) (id scope ^ "." ^ name) name
let shapes row = { row with body = List.map shape row.body }

let block scope source top =
  let file = path scope in
  let root =
    match scope with
    | Zone _ -> "zone"
    | _ -> id scope
  in
  let outer = lookup file root root top in
  let repeated = [ "may occur multiple times" ] in
  if outer.flags <> if scope = View then repeated else []
  then Source.fail "%s:%d: unexpected flags on %s" file outer.origin.line root;
  let children =
    match scope, outer.body with
    | Options, [ { kind = Group ('{', children); _ } ]
    | ( (View | Zone _)
      , [ { kind = Text "<string>"; _ }
        ; { kind = Group ('[', [ { kind = Text "<class>"; _ } ]); _ }
        ; { kind = Group ('{', children); _ }
        ] ) -> children
    | _ -> Source.fail "%s:%d: invalid %s block" file outer.origin.line root
  in
  let direct = rows file source children in
  (match scope with
   | Zone kind ->
     if List.length top <> 1 then Source.fail "%s: expected one zone block" file;
     let name, atom = if kind = "in-view" then "in-view", "<string>" else "type", kind in
     let row = lookup file (id scope ^ "." ^ name) name direct in
     if
       row.syntax <> atom
       || row.flags <> []
       || (kind = "in-view" && List.exists (fun r -> r.name = "type") direct)
     then
       Source.fail "%s:%d: expected %s %s, got %s" file row.origin.line name atom row.text
   | _ -> ());
  outer, direct
;;

let parse scope source =
  let file = path scope in
  let top = Lexer.read file source |> rows file source in
  let direct = if scope = Named then top else snd (block scope source top) in
  List.map shapes direct
;;

let rec collect file source scope entries =
  List.concat_map
    (fun row ->
       let nested =
         match List.rev row.body with
         | { kind = Group ('{', body); _ } :: _ when is_map body ->
           let child =
             if scope = "named" && List.mem row.name [ "options"; "view" ]
             then row.name
             else scope ^ "." ^ row.name
           in
           collect file source child (rows file source body)
         | _ -> []
       in
       (scope, shapes row) :: nested)
    entries
;;

let read source =
  let open_file scope =
    let file = path scope in
    let text = Source.read source file in
    file, text, rows file text (Lexer.read file text)
  in
  let file, text, top = open_file Named in
  List.iter (fun scope -> ignore (block scope text top)) [ Options; View ];
  let acl = lookup file "named.acl" "acl" top in
  if
    (shapes acl).body <> [ Atom "<string>"; Address_match_list ]
    || acl.flags <> [ "may occur multiple times" ]
  then Source.fail "%s:%d: invalid acl declaration" file acl.origin.line;
  let named = collect file text "named" top in
  let zone kind =
    let scope = Zone kind in
    let file, text, top = open_file scope in
    let header, direct = block scope text top in
    let header = shapes header in
    let origin = { header.origin with last = header.origin.line } in
    let text' = header.name ^ " " ^ header.syntax ^ ";" in
    (kind, { header with origin; text = text' }), collect file text (id scope) direct
  in
  match List.map zone (zones source) with
  | [] -> Source.fail "doc/misc/Makefile.am: missing BIND zone exports"
  | all -> named @ List.concat_map snd all, List.map fst all
;;
