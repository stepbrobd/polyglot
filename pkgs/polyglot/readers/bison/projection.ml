open Polyglot
module Rules = Map.Make (String)
module Symbols = Set.Make (String)

let make ~scope ~origin ~outside ?(envelope = fun _ -> false) rules spell =
  let add (rules, excluded) (a : Grammar.alternative) =
    let r = a.rule in
    let location = origin r in
    match outside a with
    | Some reason ->
      ( rules
      , { Schema.scope; name = Grammar.signature a; reason; count = 1; origin = location }
        :: excluded )
    | None when envelope a -> rules, excluded
    | None ->
      let branch = Schema.{ tag = a.tag; symbols = r.rhs; origin = location } in
      let prepend xs = Some (branch :: Option.value ~default:[] xs) in
      Rules.update r.lhs prepend rules, excluded
  in
  let rules, excluded =
    Grammar.alternatives rules |> List.fold_left add (Rules.empty, [])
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
  Schema.{ tokens; rules; signatures = []; text = None }, List.rev excluded
;;
