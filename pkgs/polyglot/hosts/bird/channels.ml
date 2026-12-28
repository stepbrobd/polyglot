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
   group single operands by prefix and retain other sequences as products *)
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
          [ Either.Left (List.rev words, (rule, value, origins)) ]
        | _ when List.exists keyword rule.rhs -> [ Either.Right (rule, origins) ]
        | _ -> [])
  in
  let rec groups = function
    | [] -> []
    | (words, first) :: rest ->
      let same, other = List.partition (fun (key, _) -> key = words) rest in
      (words, first :: List.map snd same) :: groups other
  in
  let singles, products = List.partition_map Fun.id (visit [] [] start) in
  groups singles, products
;;

(* expand finite aliases before combining alternatives. Leave other branches
   to statements and cite only the alternatives the field actually uses *)
let operand build read spellings branches =
  let keyword = Build.is_keyword build in
  let finite key = keyword key || key = "bool" in
  let expand (_, key, at) =
    if finite key
    then Some ([ key ], at, [])
    else if Option.is_some (read key)
    then None
    else (
      let alternatives = Build.branches build key in
      let one (r : Grammar.rule) =
        match r.rhs with
        | [ symbol ] when finite symbol -> Some symbol
        | _ -> None
      in
      let keys = List.filter_map one alternatives in
      if keys = [] || List.compare_lengths alternatives keys <> 0
      then None
      else Some (keys, at, List.map (Build.checked build) alternatives))
  in
  match List.filter_map expand branches, branches with
  | [], [ ((r : Grammar.rule), key, at) ] ->
    (match read key with
     | Some decode ->
       let kind, origins = decode r (List.length r.rhs) in
       Some (kind, at @ spellings @ origins)
     | None when Build.branches build key <> [] -> Some (Syntax key, at @ spellings)
     | None -> None)
  | [], _ -> None
  | choices, _ ->
    let add words key = if List.mem key words then words else key :: words in
    let words =
      List.fold_left (fun words (keys, _, _) -> List.fold_left add words keys) [] choices
    in
    let at =
      List.concat_map (fun (_, at, _) -> at) choices
      @ spellings
      @ List.concat_map (fun (_, _, at) -> at) choices
    in
    let keys = List.rev (List.filter keyword words) in
    let tokens, spellings = List.split (List.map (Build.keyword build) keys) in
    if not (List.mem "bool" words)
    then Some (Enum tokens, at @ spellings)
    else (
      let item, origins = Scalars.switch build in
      let kind = if tokens = [] then item else Or_token { item; tokens } in
      Some (kind, at @ spellings @ origins))
;;

let require rule expected =
  if Build.code rule <> Build.compact expected
  then Source.fail "unexpected channel action for %s" (Grammar.describe rule)
;;

let product build evidence read manual =
  let field = Scalars.field build evidence read in
  fun ((rule : Grammar.rule), origins) ->
    let labels, assigns, title =
      match rule.rhs with
      | [ "EXPORT"; "IN"; "net_any"; "imexport" ] ->
        require
          rule
          {|if (this_channel->net_type && ($3->type != this_channel->net_type)) cf_error();
          this_channel->out_subprefix = $3;
          this_channel->out_filter = $4;|};
        [ "network"; "policy" ], Some "out_filter", Some "export"
      | [ "CORK"; "THRESHOLD"; "expr"; "expr" ] ->
        require
          rule
          {|if ($3 > $4) cf_error();
          this_table->cork_threshold.low = $3;
          this_table->cork_threshold.high = $4;|};
        [ "low"; "high" ], None, None
      | _ -> [], None, None
    in
    field ~labels rule origins rule.rhs
    |> Option.map (fun (f : form) ->
      let text =
        Option.value ~default:(String.concat " " (String.split_on_char '-' f.name)) title
      in
      let assigns =
        match assigns with
        | Some _ -> assigns
        | None -> f.assigns
      in
      { f with docs = Manual.option manual rule.lhs text; assigns })
;;

let fields build (evidence : Evidence.t) ~read ~manual ~flow start =
  let groups, products = directives build start in
  let products = List.filter_map (product build evidence read manual) products in
  let project (tokens, branches) =
    let words, spellings = List.split (List.map (Build.keyword build) tokens) in
    let name = String.concat "-" words in
    Option.bind (operand build read spellings branches) (fun (kind, at) ->
      let (rule : Grammar.rule), _, _ = List.hd branches in
      let text = String.concat " " words in
      let docs = Manual.option manual rule.lhs text in
      let origins = at @ evidence.word in
      let make ?assigns ?review kind =
        Some
          (form
             ?docs
             ?assigns
             ?review
             ~cardinality:Optional
             ~origins
             name
             [ "value", kind ]
             [ Literal (text ^ " "); Argument "value"; Literal ";" ])
      in
      let require = require rule in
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
      | [ "TABLE" ], Symbol _ when rule.lhs = "channel_item_" ->
        require
          {|if (this_channel->net_type && ($2->addr_type != this_channel->net_type))
              cf_error();
            this_channel->table = $2;|};
        make ~review:"BIRD checks the table type against the channel." kind
      | [ "IMPORT" ], Or_token _ when rule.lhs = "channel_item_" ->
        require "this_channel->in_filter = $2;";
        make kind
      | [ "EXPORT" ], Or_token _ when rule.lhs = "channel_item_" ->
        require "this_channel->out_filter = $2;";
        if List.exists (fun (f : form) -> f.assigns = Some "out_filter") products
        then make ~assigns:"out_filter" kind
        else make kind
      | [ "IMPORT"; "TABLE" ], Boolean _ ->
        require "BGP_CC->import_table = $3;";
        make kind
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
  List.concat_map field groups @ products
;;

let policies build (evidence : Evidence.t) read =
  ignore (Build.plain build "channel_item" "channel_item_");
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
  let operand = function
    | "imexport" -> Some (fun _ _ -> policy, operators)
    | "net_any" -> Some (fun _ _ -> Syntax "net_any", [])
    | other -> read other
  in
  { id = "policy"; forms = [ filter; inline; where ] }, operand
;;

let note (f : form) at text = { f with origins = f.origins @ at; review = Some text }

let import_table source build (f : form) =
  if f.name <> "import-table"
  then f
  else (
    let finish = Build.find build "bgp_channel_end" "" in
    if not (Re.execp (Re.compile (Re.str "in_keep")) (Build.code finish))
    then f
    else (
      require
        finish
        {|if (!this_channel->table) cf_error();
          if (BGP_CC->import_table) this_channel->in_keep |= RIK_PREFILTER;
          this_channel = NULL;|};
      let keep = Build.find build "channel_item_" "IMPORT KEEP FILTERED bool" in
      require
        keep
        {|if ($4) this_channel->in_keep |= RIK_REJECTED;
          else if ((this_channel->in_keep & RIK_PREFILTER) == RIK_PREFILTER) cf_error();
          else this_channel->in_keep &= ~RIK_REJECTED;|};
      note
        f
        [ finish.origin
        ; keep.origin
        ; Evidence.excerpt
            source
            "nest/protocol.h"
            "#define RIK_PREFILTER (2 | RIK_REJECTED)"
        ; Evidence.excerpt
            source
            "nest/proto.c"
            "memcpy(dst, src, src->class->config_size);"
        ]
        "Enabling the import table implies import keep filtered when the channel closes. \
         Turning off an inherited import table leaves this flag set. BIRD rejects an \
         attempt to clear it."))
;;

let thresholds source f =
  let path = "nest/rt-table.c" in
  let lines = Source.read source path |> Polyglot_c.active |> Build.lines in
  let setting field =
    let pattern =
      Re.Perl.compile_pat ("^c->cork_threshold\\." ^ field ^ "=(0|[1-9][0-9]*);$")
    in
    List.filter_mapi
      (fun i line ->
         Option.map
           (fun m -> Re.Group.get m 1, origin path (i + 1))
           (Re.exec_opt pattern (Build.compact line)))
      lines
    |> Build.unique ("initial cork threshold " ^ field)
  in
  let low, a = setting "low"
  and high, b = setting "high" in
  note
    f
    [ a; b ]
    (Printf.sprintf
       "This source initializes the low and high thresholds to %s and %s. BIRD checks \
        that low is at most high."
       low
       high)
;;

let tables source build evidence read manual grammar auxiliary =
  let statements, extra = Language.statements grammar "table_opts" in
  let common = fields build evidence ~read ~manual ~flow:false "table_opt" in
  let options = common @ [ statements ] in
  let review (f : form) =
    match f.name with
    | "cork-threshold" -> thresholds source f
    | "trie" when auxiliary <> [] ->
      note
        f
        auxiliary
        "For ROA tables BIRD ignores this switch. It always indexes the auxiliary table \
         and leaves the base table without a trie."
    | _ -> f
  in
  let options = List.map review options in
  let plain = List.filter (fun (f : form) -> f.name <> "trie") options in
  [ { id = "table"; forms = plain }; { id = "table.prefix"; forms = options } ], extra
;;
