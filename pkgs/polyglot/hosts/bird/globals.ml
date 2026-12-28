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
  if words = [] || args = [] || List.exists (fun key -> branches grammar key = []) args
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
let compatible schema (grammar : grammar) start =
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
  let directives = expand [] start in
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
    | Ip { family = V4; _ } when key = "idval" -> true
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
    f.name = String.concat "-" words
    && f.identity = None
    && f.emit = Schema.join (if s.terminated then pieces else pieces @ [ Literal ";" ])
    && List.compare_lengths s.children f.args = 0
    && List.for_all2 (fun key (_, kind) -> accepts key kind) s.children f.args
  in
  fun form -> List.exists (matches form) directives
;;

(* retain the syntax of structured arguments and exclude declarations with binders *)
let derive source build evidence ~read ~manual ~root ~grammar =
  let operand name =
    match read name with
    | Some decode -> Some decode
    | None -> Some (fun _ _ -> choices build name)
  in
  let field = Scalars.field build evidence operand in
  let binder key = key = "symbol" || key = "idval" in
  let project ((r : Grammar.rule), origins) =
    match surface grammar r.rhs with
    | None -> None
    | Some { children; _ } when List.exists binder children -> None
    | Some { words; tokens; children; silent; terminated } ->
      (* the labels name the destinations *)
      if
        words = [ "FILTER"; "STACKS" ]
        && not
             (String.includes
                ~affix:"new_config->filter_vstk=$3;new_config->filter_estk=$4;"
                (Build.code r))
      then Source.fail "unexpected global action for %s" (Grammar.describe r);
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
