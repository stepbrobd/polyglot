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
  fun ranges -> Integer_expr ranges, Lazy.force origins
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

let operands source build evidence ~integer ~table =
  let boolean = lazy (switch build) in
  let ip = lazy (Evidence.addresses build evidence) in
  function
  | "bool" -> Some (fun _ _ -> Lazy.force boolean)
  | "ipa" -> Some (fun _ _ -> address (), Lazy.force ip)
  | "rtable" -> Some (fun _ _ -> table)
  | "text" -> Some (fun rule _ -> Limits.text source build evidence rule)
  | "expr" ->
    Some
      (fun rule slot ->
        let ranges, at = Limits.integer source rule slot in
        let kind, origins = integer ranges in
        kind, at @ origins)
  | _ -> None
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

let direct build (rule : Grammar.rule) slot =
  Build.check build rule;
  match Option.bind rule.action (Re.exec_opt assignment) with
  | Some groups when Re.Group.get groups 1 = string_of_int slot -> ()
  | _ ->
    Source.fail
      "stale BIRD action for %s, expected a direct assignment of $%d to a BGP_CFG field"
      (Grammar.describe rule)
      slot
;;

let quoted source build (evidence : Evidence.t) rule tokens slot =
  let kind, origins = Limits.text source build evidence rule in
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
    , origins
    , Printf.sprintf
        "%s BIRD rejects %% and names longer than %d bytes."
        review
        (evidence.max_length - 16) )
  | [ "INTERFACE" ] -> kind, origins, "A longer name would be truncated by BIRD."
  | _ ->
    direct build rule slot;
    kind, origins, review
;;

(* guards and signed storage constrain literals and referenced constants alike *)
let ranges source build rule tokens slot =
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
       direct build rule slot;
       uint32, [])
;;

type child =
  | Switch
  | Expr
  | Address
  | Text

let directives build =
  let bfd = List.mem "bfd" (Build.features build.Build.rules) in
  Directive.derive build
  |> List.filter (fun (d : Directive.t) ->
    d.branch.rule.lhs = "bgp_proto"
    && d.branch.rule.midrules = []
    && (bfd || not (List.mem "BFD" d.tokens)))
;;

let candidate (d : Directive.t) =
  match d.body with
  | [ (slot, Child arg); (_, Punctuation ';') ] ->
    let found child = Some (d, slot, child) in
    (match arg with
     | "bool" -> found Switch
     | "expr" -> found Expr
     | "ipa" -> found Address
     | "text" -> found Text
     | _ -> None)
  | _ -> None
;;

let derive source build (evidence : Evidence.t) manual ~integer directives =
  let boolean = lazy (switch build) in
  let field ((d : Directive.t), slot, arg) =
    let rule, tokens = d.branch.rule, d.tokens in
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
         | _ -> direct build rule slot);
        let kind, children = Lazy.force boolean in
        kind, children, "Use an explicit switch. BIRD checks the peer context."
      | Expr ->
        let ranges, origins = ranges source build rule tokens slot in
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
        direct build rule slot;
        ( Schema.address ()
        , Evidence.addresses build evidence
        , "Use a literal IPv4 or IPv6 address. BIRD checks the peer context." )
      | Text -> quoted source build evidence rule tokens slot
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
      (Directive.pieces build d ~name:(fun _ _ -> "value"))
  in
  List.filter_map candidate directives |> List.map field
;;

(* An empty payload denotes a statement, as distinct from an absent option.
   A keyword-only alternative may share the prefix of a numeric one. *)
let flags build (evidence : Evidence.t) manual scalars directives =
  let constant = Re.Perl.compile_pat {|^BGP_CFG->(\w+) = (-?[0-9]+|BGP_\w+);$|} in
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
    (fun (d : Directive.t) ->
       match d.body with
       | [ (_, Punctuation ';') ] -> Some (project d.branch.rule d.tokens)
       | _ -> None)
    directives
;;

(* a leading assignment identifies one shared destination *)
let write =
  let assignment = Re.Perl.compile_pat {|^(\w+)->(\w+)=([^=;]+);(.*)$|} in
  fun rule ->
    Re.exec_opt assignment (Build.code rule)
    |> Option.map (fun m ->
      Re.Group.get m 1, Re.Group.get m 2, Re.Group.get m 3, Re.Group.get m 4)
;;

let field build (evidence : Evidence.t) operand =
  let keyword = Build.is_keyword build in
  fun ?(labels = [])
    ?(silent = [])
    ?(terminated = false)
    (rule : Grammar.rule)
    origins
    tokens ->
    let arg rest token =
      let last = List.length rule.rhs - if rule.rhs = tokens then 0 else 1 in
      let slot = last - List.length rest in
      Option.map (fun read -> read rule slot) (operand token)
    in
    let rec parts names args emit sources = function
      | [] when names <> [] ->
        let name = String.concat "-" (List.rev names) in
        let assigns =
          Option.map (fun (base, field, _, _) -> base ^ "_" ^ field) (write rule)
        in
        let emit = List.rev (if terminated then emit else Literal ";" :: emit) in
        let review = Limits.description (rule.lhs, name) in
        Some
          (form
             ?assigns
             ?review
             ~origins:(sources @ evidence.word)
             name
             (List.rev args)
             emit)
      | [] -> None
      | token :: rest when List.mem token silent -> parts names args emit sources rest
      | token :: rest ->
        let sep = if emit = [] || token = "','" then emit else Literal " " :: emit in
        if keyword token
        then (
          let word, at = Build.keyword build token in
          parts (word :: names) args (Literal word :: sep) (sources @ [ at ]) rest)
        else if token = "','"
        then parts names args (Literal "," :: sep) sources rest
        else
          Option.bind (arg rest token) (fun (kind, evidence) ->
            let name =
              match List.nth_opt labels (List.length args) with
              | Some label -> label
              | None ->
                (match args, emit with
                 | [], _ when token = "bool" && rest <> [] -> "enabled"
                 | [], _ -> "value"
                 | _, Literal name :: _ when Schema.word name -> name
                 | _ -> "value" ^ string_of_int (List.length args + 1))
            in
            parts
              names
              ((name, kind) :: args)
              (Argument name :: sep)
              (sources @ evidence)
              rest)
    in
    parts [] [] [] origins tokens
;;
