open Schema_types
module D = Polyglot_extracted.Derivation
module Index = Map.Make (String)
module Names = Set.Make (String)

type renderer = at:string -> start:string -> Json.t -> string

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

(* every slot must admit a finite derivation, including mutually recursive rules *)
let check_graph starts tokens rules =
  let all = Index.fold (fun k _ seen -> Names.add k seen) tokens Names.empty in
  let rec close seen =
    let next =
      Index.fold
        (fun lhs branches acc ->
           if
             List.exists
               (fun p -> List.for_all (fun k -> Names.mem k seen) p.symbols)
               branches
           then Names.add lhs acc
           else acc)
        rules
        seen
    in
    if Names.equal next seen then seen else close next
  in
  let productive = close all in
  let rec visit seen k =
    if Names.mem k seen
    then seen
    else (
      let acc = Names.add k seen in
      match Index.find_opt k rules with
      | None when Index.mem k tokens -> acc
      | None -> Source.fail "unknown grammar symbol %S" k
      | Some branches ->
        List.fold_left (fun acc p -> List.fold_left visit acc p.symbols) acc branches)
  in
  let root seen k =
    if not (Index.mem k rules) then Source.fail "unknown grammar start %S" k;
    visit seen k
  in
  let reached = List.fold_left root Names.empty starts in
  let check k _ =
    if not (Names.mem k reached) then Source.fail "unreachable grammar symbol %S" k;
    if not (Names.mem k productive) then Source.fail "unproductive grammar symbol %S" k
  in
  Index.iter check tokens;
  Index.iter check rules
;;

let compile ~check ~starts grammar : renderer =
  let tokens = index "terminal" grammar.tokens in
  let rules = index "nonterminal" grammar.rules in
  Index.iter
    (fun k _ -> if Index.mem k tokens then Source.fail "ambiguous grammar symbol %S" k)
    rules;
  check_graph starts tokens rules;
  let token name = function
    | Fixed s ->
      if not (valid s) then Source.fail "invalid fixed token %S" name;
      None
    | Pattern pattern -> Some (Lexical.compile pattern)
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
    | Some (Fixed word) -> D.Fixed word
    | _ -> D.Slot k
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
  let lookup k tag = Option.bind (Index.find_opt k table) (Index.find_opt tag) in
  let accept k value =
    Option.fold ~none:false ~some:(fun test -> test value) (Index.find_opt k matchers)
  in
  fun ~at ~start value ->
    match D.render lookup accept start (decode at value) with
    | Some words -> String.concat " " words
    | None -> Source.fail "%s: invalid derivation for %s" at start
;;
