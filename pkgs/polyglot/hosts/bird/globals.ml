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
          match Scalars.destination build r with
          | Some ("new_config", field) -> Some field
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
