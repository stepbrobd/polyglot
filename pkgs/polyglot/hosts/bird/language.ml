open Polyglot
open Polyglot_bison
module Rules = Map.Make (String)
module Symbols = Set.Make (String)

let outside (a : Grammar.alternative) =
  if not a.active
  then Some "outside the configuration entry point"
  else if List.mem "INVALID_TOKEN" a.rule.rhs
  then Some "dummy rule without a lexer token"
  else None
;;

(* the document list implements these three productions directly *)
let envelope (a : Grammar.alternative) =
  match a.rule.lhs, a.rule.rhs with
  | "config", [ "conf_entries"; "END" ] | "conf_entries", ([] | [ "conf_entries"; "conf" ])
    -> true
  | ("config" | "conf_entries"), _ ->
    Source.fail "unexpected BIRD root %s" (Grammar.signature a)
  | _ -> false
;;

let project (build : Build.t) spell =
  let add (rules, excluded) (a : Grammar.alternative) =
    let r = a.rule in
    let location = Build.production_origin build.sources r in
    match outside a with
    | Some reason ->
      ( rules
      , Schema.
          { scope = "root"
          ; name = Grammar.signature a
          ; reason
          ; count = 1
          ; origin = location
          }
        :: excluded )
    | None when envelope a -> rules, excluded
    | None ->
      let branch = Schema.{ tag = a.tag; symbols = r.rhs; origin = location } in
      let prepend xs = Some (branch :: Option.value ~default:[] xs) in
      Rules.update r.lhs prepend rules, excluded
  in
  let rules, excluded =
    Grammar.alternatives build.rules |> List.fold_left add (Rules.empty, [])
  in
  let collect seen (p : Schema.production) =
    List.fold_left
      (fun seen k -> if Rules.mem k rules then seen else Symbols.add k seen)
      seen
      p.symbols
  in
  let terminals =
    Rules.fold (fun _ ps acc -> List.fold_left collect acc ps) rules Symbols.empty
  in
  let tokens = List.map (fun k -> k, spell k) (Symbols.elements terminals) in
  let rules = Rules.map List.rev rules |> Rules.bindings in
  Schema.{ tokens; rules }, List.rev excluded
;;

(* An occurrence of a left-recursive sequence supplies only the tail.
   The original productions remain available under the declaration root. *)
let statements ?docs (grammar : Schema.grammar) sequence =
  let open Schema in
  let tail (p : production) =
    match p.symbols with
    | first :: (_ :: _ as symbols) when first = sequence ->
      let n = String.length first + 1 in
      let tag = String.sub p.tag n (String.length p.tag - n) in
      Some { p with symbols; tag }
    | _ -> None
  in
  let branches = List.filter_map tail (List.assoc sequence grammar.rules) in
  let start, suffix, extra =
    match branches with
    | [] -> Source.fail "expected a left-recursive BIRD sequence in %s" sequence
    | [ { symbols = [ item; "';'" ]; _ } ] when List.mem_assoc item grammar.rules ->
      item, [ Literal ";" ], []
    | _ ->
      let start = sequence ^ ".item" in
      start, [], [ start, branches ]
  in
  let origins = List.map (fun (p : production) -> p.origin) branches in
  ( form
      ?docs
      ~origins
      ~cardinality:Many
      ~review:
        "One tree per statement in this block. BIRD checks parser actions and context."
      "statements"
      [ "value", Syntax start ]
      (Argument "value" :: suffix)
  , extra )
;;
