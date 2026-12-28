open Polyglot
open Polyglot_bison
open Schema

(* one-word spellings can coexist with a tree for the other alternatives *)
let choices build name =
  let keyword (r : Grammar.rule) =
    let choice word extra =
      let spelling, at = Build.keyword build word in
      Some (spelling, Build.checked build r :: at :: extra)
    in
    match r.rhs with
    | [ word ] when Build.is_keyword build word -> choice word []
    | [ word; tail ] when Build.is_keyword build word ->
      Build.branches build tail
      |> List.find_opt (fun (t : Grammar.rule) -> t.rhs = [])
      |> Option.fold ~none:None ~some:(fun t -> choice word [ Build.checked build t ])
    | _ -> None
  in
  let rules = Build.branches build name in
  let words, origins = List.split (List.filter_map keyword rules) in
  let tokens = List.sort_uniq String.compare words in
  let kind =
    if words = []
    then Syntax name
    else if
      List.compare_lengths words rules = 0
      && List.for_all (fun (r : Grammar.rule) -> List.length r.rhs = 1) rules
    then Enum tokens
    else Or_token { item = Syntax name; tokens }
  in
  kind, List.concat origins
;;

let number source integer rule slot =
  let at field maximum =
    let bound, origins =
      Limits.capacity source ~path:"conf/conf.h" ~structure:"config" field
    in
    let kind, extra = integer (maximum bound) in
    kind, origins @ extra
  in
  let check expected =
    if Build.code rule <> Build.compact expected
    then Source.fail "unexpected global action for %s" (Grammar.describe rule)
  in
  match rule.Grammar.rhs with
  | [ "THREADS"; "expr"; "';'" ] when rule.action = None -> integer Scalars.uint32
  | [ "THREADS"; "expr" ] ->
    check
      {|if ($2 < 1) cf_error();
            if (!new_config->thread_group_simple && !EMPTY_TLIST(thread_group_config, &new_config->thread_group)) cf_error();
            if (new_config->thread_group_simple == -1)
              THEAD(thread_group_config, &new_config->thread_group)->thread_count = $2;
            new_config->thread_group_simple = $2;|};
    at "thread_group_simple" (fun hi -> [ 1L, hi ])
  | [ "FILTER"; "STACKS"; "expr"; "expr"; "';'" ] ->
    check
      {|if (($3 < 16) || ($4 < 16)) cf_error();
            new_config->filter_vstk = $3;
            new_config->filter_estk = $4;|};
    at (if slot = 3 then "filter_vstk" else "filter_estk") (fun hi -> [ 16L, hi ])
  | _ ->
    let index = string_of_int slot in
    (match Scalars.write rule with
     | Some ("new_config", field, arg, rest)
       when arg = "$" ^ index || arg = "($" ^ index ^ ")" ->
       let ranges, guards = Limits.restrict ~complete:rule source index rest in
       let kind, origins =
         at field (fun cap -> List.map (fun (lo, hi) -> lo, min hi cap) ranges)
       in
       kind, guards @ origins
     | _ -> Source.fail "unexpected global action for %s" (Grammar.describe rule))
;;

let tags = function
  | [ "log_file"; "log_mask" ] -> [ "destination"; "mask" ]
  | [ "timeformat_which"; "timeformat_spec" ] -> [ "target"; "format" ]
  | [ "text"; "cli_opts" ] -> [ "socket"; "options" ]
  | [ "expr"; "expr" ] -> [ "values"; "execution" ]
  | _ -> []
;;

let prefix = "global-"

type surface =
  { words : string list
  ; tokens : string list
  ; silent : string list
  ; children : string list
  ; terminated : bool
  }

let branches grammar key = Option.value (List.assoc_opt key grammar.rules) ~default:[]

let literal (grammar : grammar) key =
  match List.assoc_opt key grammar.tokens with
  | Some (Fixed spelling) when Schema.word spelling -> Some spelling
  | _ -> None
;;

(* use the same production shape for source projection and saved schema checks *)
let surface grammar symbols =
  let ends (r : production) =
    match List.rev r.symbols with
    | "';'" :: _ -> true
    | _ -> false
  in
  let words = List.take_while (fun k -> Option.is_some (literal grammar k)) symbols in
  let tokens, terminated =
    match List.rev symbols with
    | "';'" :: tail -> List.rev tail, false
    | last :: _ ->
      let rows = branches grammar last in
      symbols, rows <> [] && List.for_all ends rows
    | [] -> [], false
  in
  let args = List.drop (List.length words) tokens in
  let parameter key = key <> "symbol" && key <> "idval" && branches grammar key <> [] in
  if words = [] || args = [] || not (List.for_all parameter args)
  then None
  else (
    let empty key =
      match branches grammar key with
      | [ { symbols = []; _ } ] -> true
      | _ -> false
    in
    let silent, children = List.partition empty args in
    Some { words; tokens; silent; children; terminated })
;;

(* a peer query needs evidence of the directive itself, including its operands.
   A matching name alone could hide an include or a protocol declaration *)
let compatible schema (grammar : grammar) forms =
  let rec expand seen lhs =
    if lhs = "proto" || List.mem lhs seen
    then []
    else
      branches grammar lhs
      |> List.concat_map (fun (r : production) ->
        match r.symbols with
        | [ child ] -> expand (lhs :: seen) child
        | symbols -> Option.to_list (surface grammar symbols))
  in
  let directives = expand [] "conf" in
  let duration (f : form) =
    match f.args with
    | [ (name, Syntax "expr_us") ] -> f.emit = [ Argument name ]
    | [ (name, Integer_expr _) ] ->
      f.emit = [ Argument name; Literal (" " ^ f.name) ]
      && List.exists
           (fun (r : production) ->
              match r.symbols with
              | [ "expr"; unit ] -> literal grammar unit = Some f.name
              | _ -> false)
           (branches grammar "expr_us")
    | _ -> false
  in
  let rec accepts key = function
    | Syntax start -> start = key
    | Or_token { item; _ } -> accepts key item
    | Quoted _ -> key = "text"
    | Boolean _ -> key = "bool"
    | Integer_expr _ -> key = "expr"
    | Ip _ -> key = "ipa"
    | Variant id -> key = "expr_us" && List.for_all duration (scope schema id).forms
    | Enum tokens ->
      let single (r : production) =
        match r.symbols with
        | [ symbol ] ->
          Option.fold
            ~none:false
            ~some:(fun w -> List.mem w tokens)
            (literal grammar symbol)
        | _ -> false
      in
      List.for_all single (branches grammar key)
    | _ -> false
  in
  let matches (f : form) s =
    let words = List.filter_map (literal grammar) s.words in
    let pieces =
      List.map (fun w -> Literal w) words @ List.map (fun (k, _) -> Argument k) f.args
      |> List.concat_map (fun part -> [ Literal " "; part ])
      |> List.drop 1
    in
    f.name = prefix ^ String.concat "-" words
    && f.identity = None
    && (f.emit = if s.terminated then pieces else pieces @ [ Literal ";" ])
    && List.compare_lengths s.children f.args = 0
    && List.for_all2 (fun key (_, kind) -> accepts key kind) s.children f.args
  in
  List.for_all
    (fun (f : form) ->
       (not (String.starts_with ~prefix f.name)) || List.exists (matches f) directives)
    forms
;;

(* retain the syntax of structured arguments and exclude declarations with binders *)
let derive source build evidence ~read ~manual ~root ~integer ~grammar =
  let operand name =
    match read name with
    | Some _ when name = "expr" -> Some (number source integer)
    | Some decode -> Some decode
    | None -> Some (fun _ _ -> choices build name)
  in
  let field = Scalars.field build evidence operand in
  let project ((r : Grammar.rule), origins) =
    match surface grammar r.rhs with
    | None -> None
    | Some { words; tokens; children; silent; terminated } ->
      let extra =
        if tokens <> r.rhs || terminated then [] else [ Build.plain build "conf" "';'" ]
      in
      let at =
        origins @ List.map (fun name -> Build.rule build name "") silent @ extra @ root
      in
      let finish (f : form) =
        let title =
          String.concat " " (List.map (fun k -> fst (Build.keyword build k)) words)
        in
        (* writes to the current log or socket belong to distinct list entries *)
        let assigns =
          match f.assigns with
          | Some id when String.starts_with ~prefix:"new_config_" id -> Some id
          | _ -> None
        in
        let cardinality =
          match assigns, words with
          | Some _, _ | _, [ ("CLI" | "EVAL" | "LOG" | "TIMEFORMAT") ] -> Many
          | _ -> Optional
        in
        { f with
          name = prefix ^ f.name
        ; assigns
        ; review =
            (match words, r.action with
             | [ "THREADS" ], None ->
               Some "This parser accepts the threads directive and ignores its value."
             | _ -> f.review)
        ; cardinality
        ; docs = Manual.global manual title ~active:(Option.is_some r.action)
        }
      in
      Option.map finish (field ~labels:(tags children) ~silent ~terminated r at tokens)
  in
  Directive.alternatives build "conf" |> List.filter_map project
;;
