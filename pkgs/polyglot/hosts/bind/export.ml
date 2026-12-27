open Polyglot
open Lexer

type scope =
  | Options
  | Primary_zone

let id = function
  | Options -> "options"
  | Primary_zone -> "zone.primary"
;;

let path = function
  | Options -> "doc/misc/options"
  | Primary_zone -> "doc/misc/primary.zoneopt"
;;

type shape =
  | Atom of string
  | Choices of string list
  | Complex

type 'a row =
  { name : string
  ; body : 'a list
  ; text : string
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

let shape token =
  let rec choices acc = function
    | [ { kind = Text s; _ } ] when keyword s -> Choices (List.rev (s :: acc))
    | { kind = Text s; _ } :: { kind = Text "|"; _ } :: rest when keyword s ->
      choices (s :: acc) rest
    | _ -> Complex
  in
  match token.kind with
  | Text s -> Atom s
  | Group ('(', body) -> choices [] body
  | _ -> Complex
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
          let row = { name; body = List.rev body; text; flags; origin } in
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

let named source =
  let file = path Options in
  Lexer.read file source
  |> rows file source
  |> List.map (fun row -> { row with body = List.map shape row.body })
;;

let parse scope source =
  let file = path scope in
  let root =
    match scope with
    | Options -> "options"
    | Primary_zone -> "zone"
  in
  let outer = Lexer.read file source |> rows file source |> lookup file root root in
  if outer.flags <> []
  then Source.fail "%s:%d: unexpected flags on %s" file outer.origin.line root;
  let children =
    match scope, outer.body with
    | Options, [ { kind = Group ('{', children); _ } ]
    | ( Primary_zone
      , [ { kind = Text "<string>"; _ }
        ; { kind = Group ('[', [ { kind = Text "<class>"; _ } ]); _ }
        ; { kind = Group ('{', children); _ }
        ] ) -> children
    | _ -> Source.fail "%s:%d: invalid %s block" file outer.origin.line root
  in
  let direct =
    rows file source children
    |> List.map (fun row -> { row with body = List.map shape row.body })
  in
  if scope = Primary_zone
  then (
    let kind = find scope "type" direct in
    if kind.body <> [ Atom "primary" ] || kind.flags <> []
    then
      Source.fail "%s:%d: expected type primary, got %s" file kind.origin.line kind.text);
  direct
;;
