open Polyglot
open Polyglot_bison
open Schema

(* an alias can add alternatives from another section of the grammar
   group rules by the literal words preceding the last operand. *)
let directives build start =
  let keyword = Build.is_keyword build in
  let rec visit seen parents lhs =
    if List.mem lhs seen
    then []
    else
      Build.branches build lhs
      |> List.concat_map (fun rule ->
        let origins = Build.checked build rule :: parents in
        match List.rev rule.rhs with
        | [ child ] when not (keyword child) -> visit (lhs :: seen) origins child
        | value :: (_ :: _ as words) when List.for_all keyword words ->
          [ List.rev words, (rule, value, origins) ]
        | _ -> [])
  in
  let rec groups = function
    | [] -> []
    | (words, first) :: rest ->
      let same, other = List.partition (fun (key, _) -> key = words) rest in
      (words, first :: List.map snd same) :: groups other
  in
  groups (visit [] [] start)
;;

(* a fixed keyword can be an alternative to a switch, either inline or
   through a nonterminal. Keep both in the public type *)
let choices build symbols =
  let boolean, tokens = List.partition (( = ) "bool") symbols in
  if tokens = [] || not (List.for_all (Build.is_keyword build) tokens)
  then None
  else (
    let tokens, origins = List.split (List.map (Build.keyword build) tokens) in
    match boolean with
    | [] -> Some (Enum tokens, origins)
    | [ _ ] ->
      let item, at = Scalars.switch build in
      Some (Or_token { item; tokens }, origins @ at)
    | _ -> None)
;;

let operand build read = function
  | [ ((rule : Grammar.rule), symbol, _) ] when not (Build.is_keyword build symbol) ->
    (match read symbol with
     | Some read -> Some (read rule (List.length rule.rhs))
     | None ->
       let branches = Build.branches build symbol in
       let single (r : Grammar.rule) =
         match r.rhs with
         | [ s ] -> Some s
         | _ -> None
       in
       let words = List.filter_map single branches in
       let enum =
         if List.compare_lengths words branches = 0 then choices build words else None
       in
       (match enum with
        | Some (kind, at) -> Some (kind, List.map (Build.checked build) branches @ at)
        | None when branches <> [] -> Some (Syntax symbol, [])
        | None -> None))
  | alternatives -> choices build (List.map (fun (_, symbol, _) -> symbol) alternatives)
;;

let fields build (evidence : Evidence.t) ~read ~manual ~known ~flow start =
  let project (tokens, branches) =
    let words, spellings = List.split (List.map (Build.keyword build) tokens) in
    let name = String.concat "-" words in
    if List.exists (fun (f : form) -> name = f.name) known
    then None
    else
      Option.bind (operand build read branches) (fun (kind, at) ->
        let (rule : Grammar.rule), _, _ = List.hd branches in
        let text = String.concat " " words in
        let docs = Manual.channel manual ~bgp:(rule.lhs = "bgp_channel_item") text in
        let origins =
          List.concat_map (fun (_, _, locations) -> locations) branches
          @ spellings
          @ at
          @ evidence.word
        in
        let make ?review ?(cardinality = Optional) kind =
          Some
            (form
               ?docs
               ?review
               ~cardinality
               ~origins
               name
               [ "value", kind ]
               [ Literal (text ^ " "); Argument "value"; Literal ";" ])
        in
        let require expected =
          if Build.code rule <> Build.compact expected
          then Source.fail "unexpected channel action for %s" (Grammar.describe rule)
        in
        let ip = Symbol [ "root.table-ipv4"; "root.table-ipv6" ] in
        let only_flow = "if (BGP_SAFI(BGP_CC->afi) != BGP_SAFI_FLOW) cf_error();" in
        match name, kind with
        | "igp-table", Symbol _ ->
          require
            {|if (BGP_CC->desc->no_igp) cf_error();
                 if ($3->addr_type == NET_IP4) BGP_CC->igp_table_ip4 = $3;
                 else if ($3->addr_type == NET_IP6) BGP_CC->igp_table_ip6 = $3;
                 else cf_error();|};
          if flow
          then None
          else
            make ~cardinality:Many ~review:"Select one IGP table per address family." ip
        | "base-table", Symbol _ ->
          require
            (only_flow
             ^ {|if (((BGP_CC->afi == BGP_AF_FLOW4) && ($3->addr_type == NET_IP4)) ||
                     ((BGP_CC->afi == BGP_AF_FLOW6) && ($3->addr_type == NET_IP6)))
                   BGP_CC->base_table = $3;
                 else cf_error();|}
            );
          if flow then make ip else None
        | "validate", Boolean _ ->
          require ("BGP_CC->validate = $2;" ^ only_flow);
          if flow then make kind else None
        | "missing-lladdr", _ ->
          make ~review:"BIRD deprecates and ignores this option." kind
        | _ -> make kind)
  in
  List.filter_map project (directives build start)
;;
