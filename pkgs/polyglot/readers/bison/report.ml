type associativity =
  | Left
  | Right
  | Nonassoc
  | Precedence

type symbol =
  { name : string
  ; tag : string option
  ; fixity : (int * associativity) option
  }

type production =
  { number : int
  ; lhs : string
  ; rhs : string list
  ; precedence : string option
  }

type t =
  { version : string
  ; filename : string
  ; start : string
  ; productions : production list
  ; terminals : symbol list
  ; nonterminals : symbol list
  }

let is_action name =
  let n = if String.starts_with ~prefix:"$@" name then 2 else 1 in
  String.length name > n
  && name.[n - 1] = '@'
  && String.for_all
       (function
         | '0' .. '9' -> true
         | _ -> false)
       (String.sub name n (String.length name - n))
;;

let syntax p =
  List.mapi (fun i s -> i + 1, s) p.rhs |> List.filter (fun (_, s) -> not (is_action s))
;;

module Names = Set.Make (String)
module By_name = Map.Make (String)

let reachable ?(keep = fun _ -> true) report =
  let rules = List.filter (fun p -> p.lhs <> "$accept" && keep p) report.productions in
  (* a declared nonterminal with no remaining rules cannot become a token *)
  let terminals = Names.of_list (List.map (fun s -> s.name) report.terminals) in
  let module P = Polyglot_extracted.Derivation in
  let symbol k = if Names.mem k terminals then P.Fixed k else P.Slot k in
  let row (p : production) = P.{ lhs = p.lhs; tag = p; body = List.map symbol p.rhs } in
  Polyglot.Derivable.trim
    ~starts:[ report.start ]
    ~lexical:(Fun.const false)
    (List.map row rules)
  |> List.map (fun p -> p.P.tag)
;;

exception Invalid of string

let invalid fmt = Printf.ksprintf (fun s -> raise (Invalid s)) fmt

(* Xmlm collapses spaces in attributes, while RHS text preserves alias spellings *)
let restore_aliases rules terminals =
  let add aliases name =
    if String.starts_with ~prefix:"\"" name
    then (
      let words = String.split_on_char ' ' name |> List.filter (( <> ) "") in
      By_name.add (String.concat " " words) name aliases)
    else aliases
  in
  let aliases =
    List.fold_left (fun acc p -> List.fold_left add acc p.rhs) By_name.empty rules
  in
  let restore name = Option.value ~default:name (By_name.find_opt name aliases) in
  ( List.map (fun p -> { p with precedence = Option.map restore p.precedence }) rules
  , List.map (fun t -> { t with name = restore t.name }) terminals )
;;

let check_grammar productions terminals numbers nonterminals =
  let names xs =
    List.fold_left
      (fun seen { name; _ } ->
         if Names.mem name seen then invalid "duplicate symbol %s" name;
         Names.add name seen)
      Names.empty
      xs
  in
  let tokens = names terminals
  and variables = names nonterminals in
  if not (Names.disjoint tokens variables)
  then invalid "ambiguous terminal and nonterminal";
  (* a midrule action expands to a private empty rule at one RHS position *)
  let actions = Names.elements (Names.filter is_action variables) in
  let check what names =
    let occurrences = List.sort String.compare (List.filter is_action names) in
    if occurrences <> actions then invalid "inconsistent midrule action %s" what
  in
  check "definitions" (List.map (fun p -> p.lhs) productions);
  check "uses" (List.concat_map (fun p -> p.rhs) productions);
  let all = Names.union tokens variables in
  List.iteri
    (fun index p ->
       let require set s =
         if not (Names.mem s set)
         then invalid "rule %d (%s) references invalid symbol %s" p.number p.lhs s
       in
       if p.number <> index then invalid "expected rule %d, got %d" index p.number;
       if is_action p.lhs && p.rhs <> []
       then invalid "midrule action %s must have an empty RHS" p.lhs;
       require variables p.lhs;
       List.iter (require all) p.rhs;
       Option.iter (require tokens) p.precedence)
    productions;
  let markers =
    List.filter_map
      (function
        | { name; _ }, 0 -> Some name
        | _ -> None)
      (List.combine terminals numbers)
  in
  match productions, markers with
  | { lhs = "$accept"; rhs = [ start; eof ]; _ } :: _, [ marker ]
    when Names.mem start variables && eof = marker -> start
  | _ -> invalid "expected an augmented $accept rule with a start symbol and end marker"
;;

let attribute attrs name = List.assoc_opt ("", name) attrs

let required attrs name =
  match attribute attrs name with
  | Some value -> value
  | None -> invalid "missing attribute %s" name
;;

let integer name value =
  match int_of_string_opt value with
  | Some i when i >= 0 -> i
  | _ -> invalid "expected a nonnegative integer for %s, got %S" name value
;;

let symbol attrs =
  let name = required attrs "name" in
  let tag =
    match required attrs "type" with
    | "" -> None
    | s -> Some s
  in
  let fixity =
    match attribute attrs "prec", attribute attrs "assoc" with
    | None, None -> None
    | Some prec, Some assoc ->
      let assoc =
        match assoc with
        | "left" -> Left
        | "right" -> Right
        | "nonassoc" -> Nonassoc
        | "precedence" -> Precedence
        | _ -> invalid "unknown associativity %S for %s" assoc name
      in
      Some (integer "prec" prec, assoc)
    | _ -> invalid "incomplete precedence declaration for %s" name
  in
  { name; tag; fixity }
;;

let parse xml =
  (* skip indentation between tags but preserve spaces in quoted literals *)
  let rec peek () =
    match Xmlm.peek xml with
    | `Data data when String.trim data = "" ->
      ignore (Xmlm.input xml);
      peek ()
    | token -> token
  in
  let take () =
    ignore (peek ());
    Xmlm.input xml
  in
  let element name f =
    match take () with
    | `El_start (("", tag), attrs) when tag = name ->
      let value = f attrs in
      (match take () with
       | `El_end -> value
       | _ -> invalid "expected </%s>" name)
    | _ -> invalid "expected <%s>" name
  in
  let text name =
    element name (fun _ ->
      match Xmlm.input xml with
      | `Data s -> s
      | _ -> invalid "expected text in <%s>" name)
  in
  let rec children read acc =
    match peek () with
    | `El_end -> List.rev acc
    | _ ->
      let child = read () in
      children read (child :: acc)
  in
  let elements wrapper name read =
    element wrapper (fun _ -> children (fun () -> element name read) [])
  in
  let rhs _ =
    match peek () with
    | `El_start (("", "empty"), _) -> element "empty" (fun _ -> [])
    | `El_start (("", "symbol"), _) -> children (fun () -> text "symbol") []
    | _ -> invalid "expected <empty/> or symbols in <rhs>"
  in
  let rule attrs =
    let number = integer "number" (required attrs "number") in
    let precedence = attribute attrs "percent_prec" in
    let lhs = text "lhs" in
    let rhs = element "rhs" rhs in
    { number; lhs; rhs; precedence }
  in
  let grammar _ =
    let rules = elements "rules" "rule" rule in
    let terminal attrs =
      symbol attrs, integer "token-number" (required attrs "token-number")
    in
    let terminals, numbers = List.split (elements "terminals" "terminal" terminal) in
    let nonterminals = elements "nonterminals" "nonterminal" symbol in
    let rules, terminals = restore_aliases rules terminals in
    let start = check_grammar rules terminals numbers nonterminals in
    start, rules, terminals, nonterminals
  in
  let document attrs =
    let version = required attrs "version" in
    let filename = text "filename" in
    let start, productions, terminals, nonterminals = element "grammar" grammar in
    (* validate XML through EOF without materializing the LR automaton *)
    (match peek () with
     | `El_start (("", "automaton"), _) ->
       Xmlm.input_tree ~el:(fun _ _ -> ()) ~data:ignore xml
     | _ -> ());
    { version; filename; start; productions; terminals; nonterminals }
  in
  ignore (Xmlm.input xml);
  let report = element "bison-xml-report" document in
  if not (Xmlm.eoi xml) then invalid "trailing XML document";
  report
;;

let read path =
  let error (line, column) message =
    Error (Printf.sprintf "%s:%d:%d: %s" path line column message)
  in
  try
    In_channel.with_open_bin path (fun channel ->
      let xml = Xmlm.make_input (`Channel channel) in
      try Ok (parse xml) with
      | Invalid message -> error (Xmlm.pos xml) message
      | Xmlm.Error (pos, e) -> error pos (Xmlm.error_message e))
  with
  | Sys_error message -> Error message
;;
