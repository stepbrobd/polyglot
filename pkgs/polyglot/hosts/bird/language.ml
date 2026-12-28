open Polyglot
open Polyglot_bison

let outside (a : Grammar.alternative) =
  if List.mem "INVALID_TOKEN" a.rule.rhs
  then Some "dummy rule without a lexer token"
  else if not a.active
  then Some "outside the configuration entry point"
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
  Projection.make
    ~scope:"root"
    ~origin:(Build.production_origin build.sources)
    ~outside
    ~envelope
    build.rules
    spell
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
