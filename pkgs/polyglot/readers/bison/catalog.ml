open Polyglot

type t =
  { start : string
  ; origin : Grammar.rule -> Schema.origin
  ; normalize : string -> string
  }

let string s = `String s

let optional f = function
  | Some x -> f x
  | None -> `Null
;;

let digest t text = string (Source.digest (t.normalize text))

let actions t (r : Grammar.rule) =
  `Assoc
    [ "final", optional (digest t) r.action
    ; "midrule", `List (List.map (digest t) r.midrules)
    ]
;;

let production t (a : Grammar.alternative) =
  let r = a.rule in
  let scope = if a.active then t.start else "other" in
  Inventory.entry
    ~origins:[ t.origin r ]
    ~kind:"production"
    ~scope
    (Grammar.signature a)
    [ "lhs", string r.lhs
    ; "rhs", `List (List.map string r.rhs)
    ; "tag", string a.tag
    ; "actions", actions t r
    ]
;;

let alternatives
      t
      ~constructor
      ~outside
      ?(envelope = fun _ -> false)
      ~(grammar : Schema.grammar)
      rules
      scopes
  =
  let cited = Hashtbl.create 128 in
  List.iter
    (fun scope ->
       List.iter
         (fun (form : Schema.form) ->
            List.iter
              (fun origin -> Hashtbl.add cited origin (Schema.form_id scope form))
              form.origins)
         scope.Schema.forms)
    scopes;
  Grammar.alternatives rules
  |> List.map (fun (a : Grammar.alternative) ->
    let origin = t.origin a.rule in
    let links = Hashtbl.find_all cited origin in
    let entry = production t a in
    match outside a with
    | Some why -> Inventory.project entry (Outside why)
    | None
      when envelope a
           || List.exists
                (fun (p : Schema.production) -> p.tag = a.tag && p.symbols = a.rule.rhs)
                (Option.value ~default:[] (List.assoc_opt a.rule.lhs grammar.rules)) ->
      Inventory.project
        ~citations:(List.filter (( <> ) constructor) links)
        entry
        (Constructor [ constructor ])
    | None when links = [] ->
      Inventory.project entry (Gap "No constructor for this production.")
    | None -> Inventory.project entry (Cited links))
;;

let symbol kind (s : Report.symbol) =
  let fixity (level, associativity) =
    let name =
      match associativity with
      | Report.Left -> "left"
      | Right -> "right"
      | Nonassoc -> "nonassoc"
      | Precedence -> "precedence"
    in
    `Assoc [ "level", `Int level; "associativity", string name ]
  in
  Inventory.entry
    ~kind
    ~scope:"parser"
    s.name
    [ "tag", optional string s.tag; "fixity", optional fixity s.fixity ]
;;

let symbols (report : Report.t) =
  let named (s : Report.symbol) = s.name <> "$accept" && not (Report.is_action s.name) in
  List.map (symbol "terminal") report.terminals
  @ List.map (symbol "nonterminal") (List.filter named report.nonterminals)
;;

let evidence t (report : Report.t) (parser : Grammar.t) rules =
  if report.start <> t.start then Source.fail "expected a grammar starting at %s" t.start;
  let section name sha =
    Inventory.entry ~kind:"source" ~scope:"parser" name [ "sha256", string sha ]
  in
  let alternatives = Grammar.alternatives rules in
  (* production order affects the resolution of reduce/reduce conflicts *)
  let order = List.map Grammar.signature alternatives |> String.concat "\n" in
  [ section "prelude" (Source.digest (t.normalize parser.prelude))
  ; section "epilogue" (Source.digest (t.normalize parser.epilogue))
  ; section "production-order" (Source.digest order)
  ]
  @ symbols report
  @ List.map (production t) alternatives
;;
