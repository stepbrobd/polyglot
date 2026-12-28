open Polyglot
open Schema
module Plan = Polyglot_nix.Plan

let template = "Template.complete_spec"
let syntax = "Derivation.render_spec"
let pruning = "Pruning.trim_exact"

let claims t : Json.t =
  let grammar =
    [ ( syntax
      , `String
          "polyglot render uses the extracted renderer. For a supplied grammar table and \
           token predicates it succeeds exactly on finite derivations with the reported \
           token yield. Native text counts as one token, whose contents only the host \
           parses. Grammar extraction, whitespace and host acceptance are outside this \
           theorem. The Nix runtime renders trees with its own evaluator, which tests \
           compare with this renderer." )
    ; ( pruning
      , `String
          "Given the set laws, faithful lookup and inhabited lexical classes, the \
           extracted filter keeps exactly the productions used in finite derivations \
           from the selected roots, with tokens and no native text as leaves. The \
           compiler rejects a grammar with any other production. Host parsing and source \
           discovery are outside this theorem." )
    ]
  in
  let signatures =
    [ ( "signatures"
      , `String
          "Operand and result types that the host states for productions and methods. \
           `any` or an absent result means that the compiler found no fixed type. It \
           does not check trees or native text against them, and the host can convert \
           constants." )
    ]
  in
  let stated g = if g.signatures = [] then [] else signatures in
  `Assoc
    ([ "inventory", `String "open"
     ; ( "access"
       , `String "The schema records selected forms without native acceptance witnesses."
       )
     ; "structure", `String "Ordered document occurrences within each scope."
     ; "typedness", `String "Counts cover individual slots and omit joint constraints."
     ; ( template
       , `String
           "Schema.check uses the extracted Template.complete with string equality. It \
            checks that template slots permute declared arguments. Slot roles, host \
            syntax and target lowering are outside the theorem." )
     ]
     @ Option.fold ~none:[] ~some:(fun g -> stated g @ grammar) t.grammar)
;;

let access f =
  let rec restriction = function
    | name, Optional_arg { item; _ } -> restriction (name, item)
    | _, Or_token { item = Variant _ | Syntax _; _ } -> None
    | name, Or_token { item = Or_symbol _ as item; _ } -> restriction (name, item)
    | _, Or_token _ ->
      Some "Only the listed tokens and the declared scalar domain are represented."
    | _, Or_symbol (Integer _) ->
      Some "Integer literals and symbols are available. Compound expressions remain open."
    | name, Or_symbol item ->
      restriction (name, item)
      |> Option.map (fun text -> text ^ " A symbol can name a constant.")
    | _, Quoted { min_length; max_length; forbid } ->
      Some
        (Printf.sprintf
           "Single-line text of %d to %d bytes. Excludes %S."
           min_length
           max_length
           ("\"" ^ forbid))
    | _, Ip { prefix = Some _; _ } ->
      Some "Only literal addresses and numeric prefix lengths are represented."
    | _, Ip { family = Both; _ } ->
      Some "Only literal IPv4 and IPv6 addresses are represented."
    | _, Ip { family = V6; _ } -> Some "Only literal IPv6 addresses are represented."
    | _, Ip { family = V4; _ } ->
      Some "Only dotted decimal IPv4 literals are represented."
    | _, Braced -> Some "The host or plugin interprets the text inside balanced braces."
    | _, Lexeme _ -> Some "Only spellings matching the lexical pattern are represented."
    | _, Word ->
      Some "Word values use ASCII letters, digits, underscores, dots and hyphens."
    | _ -> None
  in
  match List.filter_map restriction f.args |> List.sort_uniq String.compare with
  | [] -> "unknown", "The schema leaves the set of host alternatives open."
  | reasons -> "restricted", String.concat " " reasons
;;

let structure f =
  let rec single = function
    | Optional_arg { item; _ } -> single item
    | Block _ -> "block"
    | Syntax _ | Or_token { item = Syntax _; _ } -> "tree"
    | Series _ -> "series"
    | Variant _ | Or_token { item = Variant _; _ } -> "variant"
    | _ -> "leaf"
  in
  match f.args with
  | [] -> "literal"
  | [ (_, kind) ] -> single kind
  | _ -> "record"
;;

let rec typedness = function
  | Optional_arg { item; _ } -> typedness item
  | Or_token { item = Variant _; _ } -> "variant_or_token"
  | Or_token { item = Syntax _; _ } -> "syntax_or_token"
  | Or_token { item = Or_symbol _ as item; _ } -> typedness item ^ "_or_token"
  | Or_token _ -> "scalar_or_token"
  | Boolean _ | Enum _ | Ip { prefix = None; _ } -> "semantic"
  | Ip { prefix = Some _; _ } -> "address_or_prefix"
  | Variant _ -> "tagged_choice"
  | Series _ -> "ordered_choices"
  | Braced -> "balanced_text"
  | Lexeme _ | Escaped _ | Text _ | Word | Quoted _ | Identifier _ -> "lexical"
  | Symbol _ -> "reference"
  | Or_symbol item -> typedness item ^ "_or_reference"
  | Integer _ -> "range"
  | Syntax _ -> "syntax"
  | Block _ -> "child_scope"
;;

let rec uses_syntax = function
  | Syntax _ -> true
  | Optional_arg { item; _ } | Or_token { item; _ } -> uses_syntax item
  | _ -> false
;;

let tree f = List.exists (fun (_, k) -> uses_syntax k) f.args

let counts scope =
  let module Counts = Map.Make (String) in
  let count classify items =
    let add totals item =
      Counts.update
        (classify item)
        (function
          | None -> Some 1
          | Some n -> Some (n + 1))
        totals
    in
    let totals = List.fold_left add Counts.empty items in
    `Assoc (List.map (fun (k, n) -> k, `Int n) (Counts.bindings totals))
  in
  let args = List.concat_map (fun f -> f.args) scope.forms in
  [ "access", count (fun f -> fst (access f)) scope.forms
  ; "structure", count structure scope.forms
  ; "typedness", count (fun (_, kind) -> typedness kind) args
  ; ( "verification"
    , `Assoc
        ([ "schema", `Int (List.length scope.forms) ]
         @
         match List.length (List.filter tree scope.forms) with
         | 0 -> []
         | n -> [ "cli", `Int n ]) )
  ]
;;

let path xs = `List (List.map (fun x -> `String x) xs)

let target paths missing =
  let status, detail =
    if paths = [] then "missing", [ "reason", `String missing ] else "generated", []
  in
  `Assoc (("status", `String status) :: ("paths", `List (List.map path paths)) :: detail)
;;

let facts ~service plan scope f =
  let field = Plan.find plan (form_id scope f) in
  let status, reason = access f in
  let slot (name, kind) = name, `String (typedness kind) in
  let optional name = function
    | None -> []
    | Some s -> [ name, `String s ]
  in
  let unreachable = "The selected root does not reach this scope." in
  let standalone = target field.paths unreachable in
  let nixos =
    match service with
    | None when field.paths <> [] -> target [] "No service binding exposes this form."
    | base ->
      let base = Option.value ~default:[] base in
      target (List.map (fun path -> base @ path) field.paths) unreachable
  in
  [ "access", `String status
  ; "reason", `String reason
  ; "structure", `String (structure f)
  ; "typedness", `Assoc (List.map slot f.args)
  ; ( "verification"
    , `Assoc
        ([ "schema", `String template ]
         @ if tree f then [ "cli", `String syntax; "grammar", `String pruning ] else []) )
  ; ( "local"
    , `Assoc
        ([ "path", path field.path ]
         @ optional "inline" field.inline
         @ optional "sequence" field.sequence
         @ optional "notice" field.notice) )
  ; "standalone", standalone
  ; "nixos", nixos
  ]
;;

let exclusion (e : exclusion) =
  let data = Json.fields "exclusion" (Schema_json.Encode.exclusion e) in
  `Assoc (("nixos", target [] e.reason) :: data)
;;
