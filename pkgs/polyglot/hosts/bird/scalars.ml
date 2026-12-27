open Polyglot
open Schema

let uint32 = [ 0L, 4294967295L ]

let definition build =
  let rule = Build.find build "definition" "DEFINE symbol '=' term ';'" in
  match rule.action with
  | Some
      ( {|struct f_val *val = cfg_allocz(sizeof(struct f_val));
     *val = cf_eval($4, T_VOID);
     cf_define_symbol(new_config, $2, SYM_CONSTANT | val->type, val, val);|}
      | {|struct f_val *val = cf_eval($4, T_VOID);
     cf_define_symbol(new_config, $2, SYM_CONSTANT | val->type, val, val);|}
        ) -> rule.origin
  | _ -> Source.fail "stale BIRD action for %s" (Build.describe rule)
;;

let expression build (evidence : Evidence.t) =
  let rule = Build.rule build in
  [ Build.plain build "expr" "NUM"
  ; evidence.number
  ; rule "expr" "conf_expr" ~action:"cf_assert_type($1, T_INT); $$ = $1.val.i;"
  ; rule
      "conf_expr"
      "symbol_known"
      ~action:
        {|/* If the symbol is not a constant, we pass empty f_val and fail later on type check */
     $$ = (($1->class & ~0xff) == SYM_CONSTANT) ? *$1->val : (struct f_val) {};|}
  ; Build.plain build "symbol_known" "CF_SYM_KNOWN"
  ]
  @ evidence.bounds
;;

let switch build =
  let yes, on = Build.keyword build "ON" in
  let no, off = Build.keyword build "OFF" in
  ( Boolean { yes; no }
  , [ Build.rule build "bool" "ON" ~action:"$$ = 1;"
    ; Build.rule build "bool" "OFF" ~action:"$$ = 0;"
    ; on
    ; off
    ] )
;;

let quoted build (evidence : Evidence.t) rule tokens =
  let origins = [ Build.plain build "text" "TEXT"; evidence.quoted ] in
  let review = "Use a single-line string without double quotes." in
  match tokens with
  | [ "DYNAMIC"; "NAME" ] ->
    Build.check
      build
      rule
      ~action:
        {|if (strchr($4, '%')) cf_error("Forbidden character '%%' in dynamic name");
     if (strlen($4) > (SYM_MAX_LEN - 16)) cf_error("Dynamic name too long");
     BGP_CFG->dynamic_name = $4;|};
    ( Quoted
    , origins @ evidence.bounds
    , Printf.sprintf
        "%s BIRD rejects %% and names longer than %d bytes."
        review
        (evidence.max_length - 16) )
  | _ -> Quoted, origins, review ^ " BIRD checks content and length."
;;

(* only a reviewed guard may narrow a literal or its referenced constant *)
let ranges build rule tokens =
  let check action ranges =
    Build.check build rule ~action;
    ranges
  in
  match tokens with
  | [ "HOLD"; "TIME" ] ->
    check
      {|BGP_CFG->hold_time = $4; if (($4 && $4<3) || ($4>65535)) cf_error("Hold time must be in range 3-65535 or zero");|}
      [ 0L, 0L; 3L, 65535L ]
  | [ "MULTIHOP" ] ->
    check
      {|BGP_CFG->multihop = $3; if (($3<1) || ($3>255)) cf_error("Multihop must be in range 1-255");|}
      [ 1L, 255L ]
  | [ "KEEPALIVE"; "TIME" ] ->
    check
      {|BGP_CFG->keepalive_time = $4; if (($4<1) || ($4>65535)) cf_error("Keepalive time must be in range 1-65535");|}
      [ 1L, 65535L ]
  | [ "DYNAMIC"; "NAME"; "DIGITS" ] ->
    check
      {|BGP_CFG->dynamic_name_digits = $5; if ($5>10) cf_error("Dynamic name digits must be at most 10");|}
      [ 0L, 10L ]
  | _ ->
    let prefix, timer =
      match tokens with
      | (("MIN" | "MAX") as bound) :: rest -> String.lowercase_ascii bound, rest
      | _ -> "", tokens
    in
    let limit field label bits maximum =
      let slot = List.length tokens + 2 in
      let field, label =
        if prefix = "" then field, label else prefix ^ "_" ^ field, prefix ^ " " ^ label
      in
      let action =
        Printf.sprintf
          {|BGP_CFG->%s = $%d; if ($%d >= (1 << %d)) cf_error("%s must be less than %s");|}
          field
          slot
          slot
          bits
          (String.capitalize_ascii label)
          maximum
      in
      check action [ 0L, Int64.pred (Int64.shift_left 1L bits) ]
    in
    (match timer with
     | [ "GRACEFUL"; "RESTART"; "TIME" ] ->
       limit "gr_time" "graceful restart time" 12 "4096"
     | [ "LONG"; "LIVED"; "STALE"; "TIME" ] ->
       limit "llgr_time" "long-lived stale time" 24 "2^24"
     | _ ->
       if Option.exists (String.includes ~affix:"cf_error") rule.action
       then Source.fail "unreviewed BIRD guard for %s" (Build.describe rule);
       uint32)
;;

type child =
  | Switch
  | Expr
  | Address
  | Text

let candidate build ((rule : Grammar.rule), active) =
  let keyword token = List.exists (fun (t, _, _) -> token = t) build.Build.keywords in
  match active, rule.lhs, List.rev rule.rhs with
  | true, "bgp_proto", "';'" :: arg :: prefix ->
    (match List.rev prefix with
     | "bgp_proto" :: (_ :: _ as tokens) when List.for_all keyword tokens ->
       let found child = Some (rule, tokens, child) in
       (match arg with
        | "bool" -> found Switch
        | "expr" -> found Expr
        | "ipa" -> found Address
        | "text" -> found Text
        | _ -> None)
     | _ -> None)
  | _ -> None
;;

let derive build (evidence : Evidence.t) manual =
  let reference = lazy (expression build evidence) in
  let boolean = lazy (switch build) in
  let field (rule, tokens, arg) =
    let words, spellings = List.split (List.map (Build.keyword build) tokens) in
    let prefix = String.concat " " words in
    let name = String.concat "-" words in
    let docs = Manual.bgp manual prefix in
    Build.check build rule;
    let kind, children, review =
      match arg with
      | Switch ->
        let kind, children = Lazy.force boolean in
        kind, children, "Use an explicit switch. BIRD checks the peer context."
      | Expr ->
        let ranges = ranges build rule tokens in
        let review =
          match tokens with
          | [ "HOLD"; "TIME" ] ->
            "Use zero or 3 through 65535, as a decimal literal or a named integer \
             constant."
          | _ ->
            "Use a decimal literal or a named integer constant. BIRD checks the peer \
             context."
        in
        ( Integer_expr { ranges; max_length = evidence.max_length }
        , Lazy.force reference
        , review )
      | Address ->
        ( Ipv4
        , [ Build.rule build "ipa" "IP4" ~action:"$$ = ipa_from_ip4($1);"
          ; evidence.address
          ]
        , "Only literal IPv4 addresses are supported. BIRD checks the peer context." )
      | Text -> quoted build evidence rule tokens
    in
    let review =
      match rule.action with
      | Some action when String.includes ~affix:"deprecated" action ->
        "BIRD deprecates this spelling. " ^ review
      | _ -> review
    in
    form
      ~origins:((rule.origin :: children) @ spellings @ evidence.word)
      ~docs
      ~review
      name
      [ "value", kind ]
      [ Literal (prefix ^ " "); Argument "value"; Literal ";" ]
  in
  List.filter_map (candidate build) build.rules |> List.map field
;;
