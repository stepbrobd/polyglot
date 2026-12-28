open Schema_types
module D = Polyglot_extracted.Derivation
module Index = Map.Make (String)
module Names = Set.Make (String)

type renderer =
  { render : at:string -> start:string -> Json.t -> lexeme list
  ; reserved : string -> string -> bool
  }

let valid s = String.is_valid_utf_8 s && not (String.contains s '\000')

let index what rows =
  List.fold_left
    (fun map (name, value) ->
       if (not (valid name)) || String.trim name = ""
       then Source.fail "invalid %s %S" what name;
       if Index.mem name map then Source.fail "duplicate %s %S" what name;
       Index.add name value map)
    Index.empty
    rows
;;

let rec decode at = function
  | `String _ as value -> D.Leaf (Json.string at value)
  | `Assoc [ (tag, `List values) ] when valid tag ->
    D.Branch (tag, List.map (decode at) values)
  | _ -> Source.fail "%s: expected one production with an array of children or a token" at
;;

(* every published alternative must occur in a complete derivation *)
let check_graph starts tokens rules table matchers =
  List.iter
    (fun k -> if not (Index.mem k rules) then Source.fail "unknown grammar start %S" k)
    starts;
  let collect lhs branches (rows, used) =
    if branches = [] then Source.fail "empty grammar rule %S" lhs;
    let add (rows, used) (p : production) =
      let body = Index.find p.tag (Index.find lhs table) in
      let row = D.{ lhs; tag = p.tag; body } in
      row :: rows, List.fold_left (fun s key -> Names.add key s) used p.symbols
    in
    List.fold_left add (rows, used) branches
  in
  let rows, used = Index.fold collect rules ([], Names.empty) in
  Index.iter
    (fun k _ -> if not (Names.mem k used) then Source.fail "unused grammar token %S" k)
    tokens;
  let lexical key = Index.mem key matchers in
  let kept = Derivable.trim ~starts ~lexical rows in
  if List.compare_lengths rows kept <> 0
  then (
    let p = List.find (fun row -> not (List.mem row kept)) rows in
    Source.fail "unreachable or unproductive production %s -> %s" p.lhs p.tag)
;;

(* the rules that derive a separator outside braces *)
let separated table =
  let within found parts =
    let step (depth, seen) = function
      | D.Fixed { spelling = "{"; _ } -> depth + 1, seen
      | D.Fixed { spelling = "}"; _ } -> depth - 1, seen
      | D.Fixed { spelling = ";"; _ } -> depth, seen || depth = 0
      | D.Slot k -> depth, seen || (depth = 0 && Names.mem k found)
      | _ -> depth, seen
    in
    snd (List.fold_left step (0, false) parts)
  in
  let rec grow found =
    let add k branches found =
      if Index.exists (fun _ parts -> within found parts) branches
      then Names.add k found
      else found
    in
    let next = Index.fold add table found in
    if Names.equal next found then found else grow next
  in
  grow Names.empty
;;

let compile ~check ~starts ~reserved grammar : renderer =
  let tokens = index "terminal" grammar.tokens in
  let rules = index "nonterminal" grammar.rules in
  Index.iter
    (fun k _ -> if Index.mem k tokens then Source.fail "ambiguous grammar symbol %S" k)
    rules;
  let token name = function
    | Fixed s ->
      if not (valid s) then Source.fail "invalid fixed token %S" name;
      None
    | Pattern pattern ->
      if not (valid pattern) then Source.fail "invalid token pattern %S" name;
      Some (Lexical.compile ~witness:true pattern)
    | Choices choices ->
      let words = Names.of_list choices in
      if
        choices = []
        || List.length choices <> Names.cardinal words
        || not (List.for_all (fun s -> valid s && s <> "") choices)
      then Source.fail "invalid spellings for %S" name;
      Some (fun value -> Names.mem value words)
  in
  let matchers = Index.filter_map token tokens in
  let part k =
    match Index.find_opt k tokens with
    | Some (Fixed "") -> D.Silent
    | Some (Fixed word) -> D.Fixed { spelling = word; symbol = None }
    | Some _ -> D.Slot k
    | None when Index.mem k rules -> D.Slot k
    | None -> Source.fail "unknown grammar symbol %S" k
  in
  let alternatives lhs branches =
    List.fold_left
      (fun alternatives (p : production) ->
         check lhs p.origin;
         if (not (valid p.tag)) || Index.mem p.tag alternatives
         then Source.fail "invalid or duplicate production %s -> %s" lhs p.tag;
         Index.add p.tag (List.map part p.symbols) alternatives)
      Index.empty
      branches
  in
  let table = Index.mapi alternatives rules in
  check_graph starts tokens rules table matchers;
  let lookup k tag = Option.bind (Index.find_opt k table) (Index.find_opt tag) in
  let native =
    match grammar.text with
    | None -> fun _ _ -> false
    | Some { skip; stop } ->
      let enclosed = Lexical.enclosed ~skip ~stop in
      let separated = separated table in
      fun k s -> valid s && enclosed ~separated:(Names.mem k separated) s
  in
  (* native text takes the place of a tree and the host parses it *)
  let scan k spelling =
    let accepts = Option.value (Index.find_opt k matchers) ~default:(native k) in
    if accepts spelling then Some { spelling; symbol = Some k } else None
  in
  let literals id =
    let add _ parts set =
      match parts with
      | [ D.Fixed word ] -> Names.add word.spelling set
      | _ -> Source.fail "expected one fixed token per alternative in %s" id
    in
    Index.fold add (Index.find id table) Names.empty
  in
  let sets = List.map (fun id -> id, literals id) reserved in
  let reserved id word =
    match List.assoc_opt id sets with
    | Some words -> Names.mem word words
    | None -> Source.fail "unknown reserved word group %s" id
  in
  let render ~at ~start value =
    match D.render lookup scan start (decode at value) with
    | Some words -> words
    | None -> Source.fail "%s: invalid derivation for %s" at start
  in
  { render; reserved }
;;
