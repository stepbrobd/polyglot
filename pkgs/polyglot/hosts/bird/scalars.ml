open Polyglot
open Polyglot_bison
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
  | _ -> Source.fail "stale BIRD action for %s" (Grammar.describe rule)
;;

let expression_origins build (evidence : Evidence.t) =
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

let integer_expression build (evidence : Evidence.t) =
  let origins = lazy (expression_origins build evidence) in
  fun ranges ->
    Integer_expr { ranges; max_length = evidence.max_length }, Lazy.force origins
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

let assignment =
  Re.Perl.compile_pat {|^BGP_CFG->[A-Za-z_][A-Za-z0-9_]*[ \t]*=[ \t]*\$([0-9]+);$|}
;;

let destination = Re.Perl.compile_pat {|BGP_CFG->([A-Za-z_][A-Za-z0-9_]*)[ \t]*=[^=]|}

(* Only read destinations after checking the whole action. *)
let assigns (rule : Grammar.rule) =
  match Re.all destination (Option.value ~default:"" rule.action) with
  | [ group ] -> Re.Group.get group 1
  | _ -> Source.fail "expected one BIRD assignment for %s" (Grammar.describe rule)
;;

let direct build (rule : Grammar.rule) tokens =
  Build.check build rule;
  (* bgp_proto occupies slot 1, followed by one slot per keyword *)
  let slot = List.length tokens + 2 in
  match Option.bind rule.action (Re.exec_opt assignment) with
  | Some groups when Re.Group.get groups 1 = string_of_int slot -> ()
  | _ ->
    Source.fail
      "stale BIRD action for %s, expected a direct assignment of $%d to a BGP_CFG field"
      (Grammar.describe rule)
      slot
;;

let quoted build (evidence : Evidence.t) rule tokens =
  let origins = [ Build.plain build "text" "TEXT"; evidence.quoted ] in
  let kind = Quoted { allow_backslash = true; nonempty = false } in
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
    ( kind
    , origins @ evidence.bounds
    , Printf.sprintf
        "%s BIRD rejects %% and names longer than %d bytes."
        review
        (evidence.max_length - 16) )
  | _ ->
    (match tokens with
     | [ "INTERFACE" ] ->
       Build.check build rule ~action:"BGP_CFG->iface = if_get_by_name($3);"
     | _ -> direct build rule tokens);
    kind, origins, review ^ " BIRD checks content and length."
;;

(* guards and signed storage constrain literals and referenced constants alike *)
let ranges source build rule tokens =
  let check ?(origins = []) action ranges =
    Build.check build rule ~action;
    ranges, origins
  in
  let declaration line =
    let path = "proto/bgp/bgp.h" in
    Evidence.section path (Source.read source path) line 1 (Source.digest ("  " ^ line))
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
  | [ "START"; "DELAY"; "TIME" ] ->
    check
      {|BGP_CFG->connect_delay_time = $5; cf_warn("%s: Start delay time option is deprecated, use connect delay time", this_proto->name);|}
      uint32
  | [ "SEND"; "HOLD"; "TIME" ] ->
    check
      ~origins:[ declaration "int send_hold_time;" ]
      "BGP_CFG->send_hold_time = $5;"
      [ 0L, 2147483647L ]
  | [ "ALLOW"; "LOCAL"; "AS" ] ->
    let path = "proto/bgp/attrs.c" in
    let increment = "int num = p->cf->allow_local_as + 1;" in
    check
      ~origins:
        [ declaration
            "int allow_local_as;\t\t\t/* Allow that number of local ASNs in incoming \
             AS_PATHs */"
        ; Evidence.section
            path
            (Source.read source path)
            increment
            1
            (Source.digest ("  " ^ increment))
        ]
      "BGP_CFG->allow_local_as = $5;"
      [ 0L, 2147483646L ]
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
       direct build rule tokens;
       uint32, [])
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

let derive source build (evidence : Evidence.t) manual ~integer =
  let boolean = lazy (switch build) in
  let field (rule, tokens, arg) =
    let words, spellings = List.split (List.map (Build.keyword build) tokens) in
    let prefix = String.concat " " words in
    let name = String.concat "-" words in
    let docs = Manual.bgp manual prefix in
    let kind, children, review =
      match arg with
      | Switch ->
        (match tokens with
         | [ "BFD" ] ->
           Build.check
             build
             rule
             ~action:"if ($3) init_bfd_opts(&BGP_CFG->bfd); else BGP_CFG->bfd = NULL;"
         | _ -> direct build rule tokens);
        let kind, children = Lazy.force boolean in
        kind, children, "Use an explicit switch. BIRD checks the peer context."
      | Expr ->
        let ranges, origins = ranges source build rule tokens in
        let review =
          match tokens with
          | [ "HOLD"; "TIME" ] ->
            "Use zero or 3 through 65535, as a decimal literal or a named integer \
             constant."
          | [ "SEND"; "HOLD"; "TIME" ] ->
            "Polyglot limits the value to 2147483647 because BIRD stores it in a signed \
             int."
          | [ "ALLOW"; "LOCAL"; "AS" ] ->
            "Polyglot limits the value to 2147483646 because BIRD adds one to the signed \
             int when checking the AS path."
          | _ ->
            "Use a decimal literal or a named integer constant. BIRD checks the peer \
             context."
        in
        let kind, children = integer ranges in
        kind, origins @ children, review
      | Address ->
        direct build rule tokens;
        ( Schema.address ()
        , Evidence.addresses build evidence
        , "Use a literal IPv4 or IPv6 address. BIRD checks the peer context." )
      | Text -> quoted build evidence rule tokens
    in
    let review =
      match rule.action with
      | Some action when String.includes ~affix:"deprecated" action ->
        "BIRD deprecates this spelling. " ^ review
      | _ -> review
    in
    form
      ~assigns:(assigns rule)
      ~cardinality:Many
      ~origins:((rule.origin :: children) @ spellings @ evidence.word)
      ~docs
      ~review
      name
      [ "value", kind ]
      [ Literal (prefix ^ " "); Argument "value"; Literal ";" ]
  in
  List.filter_map (candidate build) build.rules |> List.map field
;;

(* An empty payload denotes a statement, as distinct from an absent option.
   A keyword-only alternative may share the prefix of a numeric one. *)
let flags build (evidence : Evidence.t) manual scalars =
  let constant = Re.Perl.compile_pat {|^BGP_CFG->(\w+) = (-?[0-9]+|BGP_\w+);$|} in
  let keyword token = List.exists (fun (t, _, _) -> token = t) build.Build.keywords in
  let project (rule : Grammar.rule) tokens =
    let words, spellings = List.split (List.map (Build.keyword build) tokens) in
    let prefix = String.concat " " words in
    let name = String.concat "-" words in
    let name =
      if List.exists (fun (f : form) -> f.name = name) scalars
      then name ^ "-default"
      else name
    in
    let assigns, review =
      match tokens, Option.bind rule.action (Re.exec_opt constant) with
      | [ "BFD"; "GRACEFUL" ], _ ->
        Build.check
          build
          rule
          ~action:"init_bfd_opts(&BGP_CFG->bfd); BGP_CFG->bfd->mode = BGP_BFD_GRACEFUL;";
        "bfd", "Enable graceful BFD mode."
      | _, Some groups ->
        Build.check build rule;
        let field = Re.Group.get groups 1
        and value = Re.Group.get groups 2 in
        field, Printf.sprintf "Assign %s to %s." value field
      | _ -> Source.fail "unknown BIRD keyword action for %s" (Grammar.describe rule)
    in
    form
      ~assigns
      ~cardinality:Many
      ~review
      ~origins:((rule.origin :: spellings) @ evidence.word)
      ~docs:(Manual.bgp manual prefix)
      name
      []
      [ Literal (prefix ^ ";") ]
  in
  List.filter_map
    (fun ((rule : Grammar.rule), active) ->
       match active, rule.lhs, rule.rhs with
       | true, "bgp_proto", "bgp_proto" :: tail ->
         (match List.rev tail with
          | "';'" :: (_ :: _ as tokens) when List.for_all keyword tokens ->
            Some (project rule (List.rev tokens))
          | _ -> None)
       | _ -> None)
    build.rules
;;
