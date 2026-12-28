open Polyglot
open Polyglot_bison
open Schema

(* the peer query treats a channel as a local update. Check direct access
   even in operand actions, and review new calls at the channel boundary *)
let check_peer_access build =
  let borrowed =
    Re.Perl.compile_pat
      {|channel_config_get\(&channel_bgp,desc->name,desc->net,this_proto\)|cf_warn\(,this_proto->name,this_channel->name\)|}
  in
  let peer =
    Re.Perl.compile_pat
      {|this_proto|BGP_CFG|->(?:proto|disabled|(?:local|remote)_(?:as|ip|port)|peer_type|hold_time|multihop|connect_delay_time)\b|}
  in
  let call = Re.Perl.compile_pat {|\b(\w+)\s*\(|} in
  let check (rule : Grammar.rule) code =
    let fail () = Source.fail "unexpected peer access in %s" (Grammar.describe rule) in
    let code = Polyglot_c.active code in
    if Re.execp peer (Re.replace_string borrowed ~by:"" (Build.compact code)) then fail ();
    if
      List.mem
        rule.lhs
        [ "bgp_channel_item"; "channel_item"; "channel_item_"; "bgp_channel_end" ]
    then
      List.iter
        (fun m ->
           if
             not
               (List.mem
                  (Re.Group.get m 1)
                  [ "if"; "cf_warn"; "cf_error"; "check_u16"; "BGP_AFI"; "BGP_SAFI" ])
           then fail ())
        (Re.all call code)
  in
  List.iter
    (fun (r : Grammar.rule) ->
       Option.iter (check r) r.action;
       List.iter (check r) r.midrules)
    (Build.below build "bgp_proto_channel")
;;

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
        let docs = Manual.option manual rule.lhs text in
        let origins =
          List.concat_map (fun (_, _, locations) -> locations) branches
          @ spellings
          @ at
          @ evidence.word
        in
        let make ?review kind =
          Some
            (form
               ?docs
               ?review
               ~cardinality:Optional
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
        let canonical () =
          if name <> String.lowercase_ascii (String.concat "-" tokens)
          then Source.fail "unexpected channel keyword for %s" (Grammar.describe rule)
        in
        if rule.lhs = "table_opt" && tokens = [ "TRIE" ] then canonical ();
        if rule.lhs = "table_opt" && tokens = [ "SORTED" ]
        then require "this_table->sorted = $2;";
        match tokens, kind with
        | [ "IGP"; "TABLE" ], Symbol _ ->
          canonical ();
          require
            {|if (BGP_CC->desc->no_igp) cf_error();
                 if ($3->addr_type == NET_IP4) BGP_CC->igp_table_ip4 = $3;
                 else if ($3->addr_type == NET_IP6) BGP_CC->igp_table_ip6 = $3;
                 else cf_error();|};
          if flow then None else make ip
        | [ "BASE"; "TABLE" ], Symbol _ ->
          canonical ();
          require
            (only_flow
             ^ {|if (((BGP_CC->afi == BGP_AF_FLOW4) && ($3->addr_type == NET_IP4)) ||
                     ((BGP_CC->afi == BGP_AF_FLOW6) && ($3->addr_type == NET_IP6)))
                   BGP_CC->base_table = $3;
                 else cf_error();|}
            );
          if flow then make ip else None
        | [ "VALIDATE" ], Boolean _ ->
          require ("BGP_CC->validate = $2;" ^ only_flow);
          if flow then make kind else None
        | [ "MISSING"; "LLADDR" ], _ ->
          require "cf_warn(, this_proto->name, this_channel->name);";
          make ~review:"BIRD deprecates and ignores this option." kind
        | ([ "IGP"; "TABLE" ] | [ "BASE"; "TABLE" ] | [ "VALIDATE" ]), _ ->
          Source.fail "unknown channel operand for %s" (Grammar.describe rule)
        | _ -> make kind)
  in
  let field ((tokens, _) as entry) =
    match project entry with
    | None -> []
    | Some f when tokens = [ "IGP"; "TABLE" ] -> Families.igp f
    | Some f -> [ f ]
  in
  List.concat_map field (directives build start)
;;

let policies build (evidence : Evidence.t) manual =
  let word = Build.keyword build in
  let rule = Build.rule build in
  let token (r : Grammar.rule) =
    match r.rhs with
    | [ key ] when Build.is_keyword build key ->
      let text, at = word key in
      Some (text, [ Build.checked build r; at ])
    | _ -> None
  in
  let tokens, origins =
    List.filter_map token (Build.branches build "imexport") |> List.split
  in
  let policy = Or_token { item = Variant "policy"; tokens } in
  let operators =
    (rule "imexport" "ALL" ~action:"$$ = FILTER_ACCEPT;"
     :: rule "imexport" "NONE" ~action:"$$ = FILTER_REJECT;"
     :: List.concat origins)
    @ evidence.word
  in
  let branch name keyword origins item =
    let prefix, at = word keyword in
    form
      ~origins:(origins @ (at :: evidence.word))
      name
      [ "value", item ]
      [ Literal (prefix ^ " "); Argument "value" ]
  in
  let filter =
    branch
      "filter"
      "FILTER"
      (Functions.filter_ref build @ evidence.bounds)
      (Symbol [ "root.filter" ])
  in
  let inline =
    branch
      "inline"
      "FILTER"
      [ rule "imexport" "FILTER filter"; rule "filter" "$@ filter_body" ]
      (Syntax "filter_body")
  in
  let where =
    Build.branches build "where_filter"
    |> List.filter (fun (r : Grammar.rule) ->
      List.filter (( <> ) "$@") r.rhs = [ "WHERE"; "term" ])
    |> Build.unique "channel where expression"
    |> Build.checked build
  in
  let where =
    branch
      "where"
      "WHERE"
      [ Build.plain build "imexport" "where_filter"; where ]
      (Syntax "term")
  in
  let make ?assigns name tokens origins args tail =
    let words, spellings = List.split (List.map word tokens) in
    let origins =
      origins
      @ [ Build.plain build "channel_item" "channel_item_" ]
      @ spellings
      @ operators
    in
    let docs = Manual.lookup ~whole:true manual ("proto-" ^ List.hd words) in
    let head = Literal (String.concat " " words ^ " ") in
    form ?assigns ~origins ~docs name args ((head :: tail) @ [ Literal ";" ])
  in
  let prefix = [ "EXPORT"; "IN"; "net_any"; "imexport" ] in
  let subnet =
    Build.branches build "channel_item_"
    |> List.filter_map (fun (r : Grammar.rule) ->
      if r.rhs <> prefix
      then None
      else (
        Build.check build r;
        if
          not
            (String.ends_with
               ~suffix:"this_channel->out_subprefix=$3;this_channel->out_filter=$4;"
               (Build.code r))
        then Source.fail "unknown BIRD export prefilter action";
        Some
          (make
             ~assigns:"out_filter"
             "export-in"
             [ "EXPORT"; "IN" ]
             [ r.origin ]
             [ "network", Syntax "net_any"; "policy", policy ]
             [ Argument "network"; Literal " "; Argument "policy" ])))
  in
  let direction ?assigns token action =
    let name = fst (word token) in
    make
      ?assigns
      name
      [ token ]
      [ rule "channel_item_" (token ^ " imexport") ~action ]
      [ "value", policy ]
      [ Argument "value" ]
  in
  let import = direction "IMPORT" "this_channel->in_filter = $2;" in
  let export =
    direction
      ?assigns:(if subnet = [] then None else Some "out_filter")
      "EXPORT"
      "this_channel->out_filter = $2;"
  in
  { id = "policy"; forms = [ filter; inline; where ] }, import :: export :: subnet
;;

let tables build evidence read manual grammar auxiliary =
  let statements, extra = Language.statements grammar "table_opts" in
  let common = fields build evidence ~read ~manual ~known:[] ~flow:false "table_opt" in
  let more = Scalars.field build evidence read in
  let pair (rule : Grammar.rule) =
    match List.rev rule.rhs with
    | "expr" :: "expr" :: _ ->
      let labels =
        if rule.rhs = [ "CORK"; "THRESHOLD"; "expr"; "expr" ]
        then [ "low"; "high" ]
        else []
      in
      more ~labels rule [ Build.checked build rule ] rule.rhs
      |> Option.map (fun (f : form) ->
        let words = String.concat " " (String.split_on_char '-' f.name) in
        { f with docs = Manual.option manual rule.lhs words })
    | _ -> None
  in
  let options =
    common @ List.filter_map pair (Build.branches build "table_opt") @ [ statements ]
  in
  let review (f : form) =
    if f.name <> "trie" || auxiliary = []
    then f
    else
      { f with
        origins = f.origins @ auxiliary
      ; review =
          Some
            "For ROA tables BIRD ignores this switch. It always indexes the auxiliary \
             table and leaves the base table without a trie."
      }
  in
  let options = List.map review options in
  let plain = List.filter (fun (f : form) -> f.name <> "trie") options in
  [ { id = "table"; forms = plain }; { id = "table.prefix"; forms = options } ], extra
;;
