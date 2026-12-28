open Polyglot
open Polyglot_bison

let keyword build token =
  let spelling, at = Build.keyword build token in
  if spelling <> String.lowercase_ascii token
  then Source.fail "unexpected BIRD spelling %S for %s" spelling token;
  at
;;

let filter_symbol build =
  build.Build.rules
  |> List.filter_map (function
    | ( { Grammar.lhs = "filter"; rhs = [ (("CF_SYM_KNOWN" | "symbol_known") as s) ]; _ }
      , true ) -> Some s
    | _ -> None)
  |> Build.unique "named filter"
;;

let filter_ref build =
  let rule = Build.rule build in
  let symbol = filter_symbol build in
  [ rule "imexport" "FILTER filter" ~action:"$$ = $2;"
  ; rule
      "filter"
      symbol
      ~action:"cf_assert_symbol($1, SYM_FILTER);\n     $$ = $1->filter;"
  ; keyword build "FILTER"
  ]
  @
  if symbol = "symbol_known"
  then [ Build.plain build "symbol_known" "CF_SYM_KNOWN" ]
  else []
;;

let grammar_med build attrs =
  let alternatives =
    build.Build.rules
    |> List.filter_map (function
      | { Grammar.lhs = "dynamic_attr"; rhs = [ "BGP_MED" ]; _ }, true -> Some true
      | _ -> None)
  in
  let registrations =
    Build.lines attrs
    |> List.filter_map (fun line ->
      if String.trim line = "bgp_register_attrs(void)" then Some false else None)
  in
  Build.unique "BGP MED grammar or registration" (alternatives @ registrations)
;;

let initialization source build =
  let base = "conf/confbase.Y" in
  let actions = Grammar.initial_actions (Source.read source base) in
  if List.map snd actions <> List.map snd build.Build.initial_actions
  then Source.fail "BIRD %%initial-action does not match %s" base;
  match actions with
  | [] -> []
  | [ (line, "f_parse_init();") ] ->
    let original, assembled =
      Evidence.prelude
        source
        ~path:"filter/config.Y"
        ~name:"f_parse_init"
        {|f_parse_init(void)
{
  this_function = NULL;
  this_for_scope = NULL;
  f_method_scope_pos = -1;
}|}
    in
    [ Schema.origin base line; original; assembled ]
  | _ -> Source.fail "unreviewed BIRD %%initial-action"
;;

let integer_constant build =
  let rule = Build.rule build in
  [ rule "term" "constant" ~action:"$$ = $1;"
  ; rule
      "constant"
      "NUM"
      ~action:
        "$$ = f_new_inst(FI_CONSTANT, (struct f_val) { .type = T_INT, .val.i = $1, });"
  ]
;;

let definitions build ~wrapped ~initialized =
  (* bind the checks to the selected actions, including those between symbols *)
  let lines body =
    Polyglot_c.active ~keep_literals:true body
    |> Build.lines
    |> List.map String.trim
    |> List.filter (( <> ) "")
  in
  let check nonterminal rhs midrules action =
    let r = Build.find build nonterminal rhs in
    if List.map lines r.midrules <> midrules || Option.map lines r.action <> Some action
    then Source.fail "unexpected BIRD actions for %s" nonterminal;
    [ r.origin; Build.plain build "conf" nonterminal ]
  in
  let enter = if wrapped then [] else [ "cf_enter_filters();" ] in
  let leave = if wrapped then [] else [ "cf_exit_filters();" ] in
  let define =
    [ {|DBG( "Beginning of function %s\n", $2->name );|}
    ; "this_function = cf_define_symbol(new_config, $2, SYM_FUNCTION, function, NULL);"
    ]
    @ enter
    @ [ "cf_push_scope(new_config, this_function);" ]
  in
  let prototype =
    lines
      {|struct f_line *dummy = cfg_allocz(sizeof(struct f_line));
    this_function->function = dummy;
    dummy->return_type = $5;
    while ($4) {
      struct f_arg *tmp = $4;
      $4 = $4->next;
      tmp->next = dummy->arg_list;
      dummy->arg_list = tmp;
      dummy->args++;
    }|}
  in
  let finish =
    [ "$7->args = this_function->function->args;"
    ; "$7->arg_list = this_function->function->arg_list;"
    ; "$7->return_type = this_function->function->return_type;"
    ; (if initialized then "this_function->function = $7;" else "$2->function = $7;")
    ; "cf_pop_scope(new_config);"
    ]
    @ leave
    @ if initialized then [ "this_function = NULL;" ] else []
  in
  let begin_filter =
    [ "$2 = cf_define_symbol(new_config, $2, SYM_FILTER, filter, NULL);" ]
    @ enter
    @ [ "cf_push_scope( new_config, $2 );"; "this_function = NULL;" ]
  in
  let end_filter =
    [ "struct filter *f = cfg_alloc(sizeof(struct filter));"
    ; "*f = (struct filter) { .sym = $2, .root = $4 };"
    ; "$2->filter = f;"
    ; "cf_pop_scope(new_config);"
    ]
    @ leave
  in
  if wrapped && not initialized then Source.fail "missing BIRD filter initialization";
  ( check
      "function_def"
      "FUNCTION symbol $@ function_args function_type $@ function_body"
      [ define; prototype ]
      finish
  , check "filter_def" "FILTER symbol $@ filter_body" [ begin_filter ] end_filter )
;;

(* the two presentations share binders and command order. only grammar bodies
   admit a preamble, an omitted result type or an empty command sequence *)
type syntax =
  { fn : Schema.origin list
  ; filter : Schema.origin list
  ; parameter : Schema.origin
  ; body : Schema.origin list
  ; commands : Schema.origin list
  }

let review source path = Evidence.section path (Source.read source path)

let attributes source build ~wrapped ~manual ~lexer =
  let rule = Build.rule build in
  let word = keyword build in
  let review = review source in
  let lex = Evidence.lexer_section lexer in
  if not (Build.has_bgp build.Build.rules)
  then []
  else (
    if grammar_med build (Source.read source "proto/bgp/attrs.c") <> wrapped
    then Source.fail "inconsistent BGP MED and filter grammar";
    let med : Schema.doc = manual "rta-bgp-med" in
    word "BGP_MED"
    :: med.origin
    ::
    (if wrapped
     then
       [ rule
           "dynamic_attr"
           "BGP_MED"
           ~action:
             "$$ = f_new_dynamic_attr(EAF_TYPE_INT, T_INT, EA_CODE(PROTOCOL_BGP, \
              BA_MULTI_EXIT_DISC));\t$$.flags = BAF_OPTIONAL;"
       ; rule
           "term"
           "dynamic_attr"
           ~action:
             "$$ = f_new_inst(FI_EA_GET, f_new_inst(FI_CONSTANT, (struct f_val) { .type \
              = T_ROUTE, .val.rte = NULL }), $1);"
       ; rule
           "cmd"
           "dynamic_attr '=' term ';'"
           ~action:"$$ = f_new_inst(FI_EA_SET, $3, $1);"
       ]
     else (
       let attrs = review "proto/bgp/attrs.c" in
       [ attrs
           "[BA_MULTI_EXIT_DISC] = {"
           8
           "fca599c0efde583049ceaeb66ca25b0e921ca1a56ace1d32156eac9092da8c4b"
       ; attrs
           "bgp_register_attrs(void)"
           18
           "a385cfd0c2bce1bf01154b610b9acabe482c8acc8ece637c10ff5ec03ef86b0c"
       ; review
           "proto/bgp/bgp.c"
           "void bgp_build(void)"
           4
           (Source.digest
              "void bgp_build(void)\n\
               {\n\
              \  proto_build(&proto_bgp);\n\
              \  bgp_register_attrs();")
       ; review
           "nest/rt-attr.c"
           "ea_register_init(struct ea_class *clp)"
           12
           "06a7c02ece47af0ea6a030ee18d325442df2eb5eeedd8b244d8da66984b9d391"
       ; lex
           "ea_lex_register(struct ea_class *def)"
           6
           "a6dc0c2245c594a6c0548febaab0e7a1cf9fd158a8351710943f05c09c7eb3a2"
       ; lex
           "cf_enter_filters(void)"
           12
           "94890209a807b504aecb0ead98fc07832e21d2c272e414802ffa54bb68392de1"
       ])))
;;

let variables build parser ~wrapped =
  let rule = Build.rule build in
  if wrapped
  then
    [ Build.plain build "symbol_known" "CF_SYM_KNOWN"
    ; rule "symbol_value" "symbol_known"
    ; parser
        "symbol_value: symbol_known"
        17
        "0a2acd12babb14854fc2a4bd22007534554123dd5499e4ae7de978684aa405d2"
    ; rule "term" "symbol_value" ~action:"$$ = $1;"
    ; rule "cmd" "symbol_known '=' term ';'"
    ; parser
        "| symbol_known '=' term ';' {"
        12
        "7a154910203fcdd682ed6ce54f2a5de298eeccd43728102e1807a6752cd525f3"
    ]
  else
    [ rule "lvalue" "CF_SYM_KNOWN"
    ; parser
        "lvalue:"
        17
        "9291263cfcd4037e5c41e81600896555092f603fb25dc555002b1d761e3dddef"
    ; parser
        "f_lval_getter(struct f_lval *lval)"
        28
        "e915ad0c1f6eaf98e875377062141356b47057ba6726a8807ec06c1a9ebbab32"
    ; rule "term" "lvalue" ~action:"$$ = f_lval_getter(&$1);"
    ; rule "cmd" "lvalue '=' term ';'" ~action:"$$ = f_lval_setter(&$1, $3);"
    ]
;;

let read source build ~(evidence : Evidence.t) ~manual =
  let symbol = filter_symbol build in
  let wrapped = symbol = "symbol_known" in
  let initial = initialization source build in
  let rule = Build.rule build in
  let word = keyword build in
  let parser =
    let path = "filter/config.Y" in
    let text = Source.read source path in
    Evidence.section ~active:(Polyglot_c.active ~path text) path text
  in
  let instruction = review source "filter/f-inst.c" in
  let body =
    [ rule
        "function_body"
        "function_vars '{' cmds '}'"
        ~action:"$$ = f_linearize($3, 0);\n     $$->vars = $1;"
    ; rule "function_vars" "" ~action:"$$ = 0;"
    ]
  in
  let commands =
    [ rule "cmds" "cmds_int" ~action:"$$ = $1.begin;"
    ; Build.plain build "cmds_int" "cmd_prep"
    ; rule "cmds_int" "cmds_int cmd_prep"
    ; rule "cmd_prep" "cmd_var"
    ]
  in
  let common =
    [ Build.plain build "symbol" "CF_SYM_UNDEFINED"
    ; word "INT"
    ; evidence.number
    ; snd evidence.lexer.punctuation
    ; rule "type" "INT" ~action:"$$ = T_INT;"
    ]
    @ body
    @ commands
    @ [ parser
          "cmd_prep: cmd_var {"
          20
          "b762dc4607ad95f8613bd5398480f9c688809dfe342670c10dbcc8fbb3fd9bfa"
      ; Build.plain build "cmd_var" "var"
      ; Build.plain build "cmd_var" "cmd"
      ; rule
          "var"
          "type symbol ';'"
          ~action:
            {|struct symbol *sym = cf_define_symbol(new_config, $2, SYM_VARIABLE | $1, offset, f_new_var(sym_->scope));
     $$ = f_new_inst(FI_VAR_INIT0, sym);|}
      ; instruction
          "INST(FI_VAR_SET, 1, 0) {"
          15
          "b67d98f1c7cd55138ba98ed15f0005c7f890320ff7ccd99bb559e6d517bdb6a6"
      ; rule "term" "'(' term ')'" ~action:"$$ = $2;"
      ; rule "term" "term '+' term" ~action:"$$ = f_new_inst(FI_ADD, $1, $3);"
      ; rule "term" "term '/' term" ~action:"$$ = f_new_inst(FI_DIVIDE, $1, $3);"
      ; instruction
          "INST(FI_ADD, 2, 1) {"
          5
          "89a8cada577deb6e6f8ec1aba44f823675b2e7fc31e5d143325e275aec967ebe"
      ; instruction
          "INST(FI_DIVIDE, 2, 1) {"
          6
          "c1df75286c946f60592c0735ad9665ba60857eff8594548155be4fef13767ccd"
      ; Build.plain build "term" "function_call"
      ; rule
          "function_call"
          (symbol ^ " '(' var_list ')'")
          ~action:
            {|if ($1->class != SYM_FUNCTION)
       cf_error("You can't call something which is not a function. Really.");

     $$ = f_new_inst(FI_CALL, $3, $1);|}
      ; rule "var_list" "var_list_r"
      ; rule "var_list_r" ""
      ; rule "var_list_r" "term"
      ; rule "var_list_r" "var_list_r ',' term"
      ; parser
          "var_list_r:"
          20
          "b745df7f40c88511db774cf443401f02a1c4c32b647824c3e7329831481fe07d"
      ; instruction
          "INST(FI_CALL, 0, 1) {"
          25
          (if wrapped
           then "3c4192e3c47a5994b3e898efc410d7d9b5834a12ba3ea9025a8c3e00e7ab58d2"
           else "8ca6d112a3d99c6eea8ad10c99d281e62950c97618c3c9b36c8dd43208d5fc8d")
      ]
    @ variables build parser ~wrapped
    @ attributes source build ~wrapped ~manual ~lexer:evidence.lexer
    @ integer_constant build
    @ initial
    @ evidence.word
    @ evidence.bounds
  in
  let function_header, filter_header =
    definitions build ~wrapped ~initialized:(initial <> [])
  in
  let parameter = rule "function_argsn" "function_argsn type symbol ';'" in
  let parameters =
    [ rule "function_args" "'(' ')'"
    ; rule "function_args" "'(' function_argsn type symbol ')'"
    ; rule "function_argsn" ""
    ; parameter
    ]
  in
  let returns =
    [ rule "function_type" "IMP type" ~action:"$$ = $2;"
    ; Lexer.implication evidence.lexer
    ]
  in
  let functions =
    function_header
    @ [ word "FUNCTION"; word "RETURN" ]
    @ parameters
    @ returns
    @ [ parser
          "function_argsn:"
          31
          "2180e793f86a2dcf3dede1801e888757ddfe6cb1b872bc864bd0c4a5b3338b13"
      ; rule "cmd" "RETURN term ';'"
      ; parser
          "| RETURN term ';' {"
          16
          "24954773d1b1a07a0c179df51c751238ed12a84320fa543aab4ebe86d0fcfbaa"
      ]
  in
  let filter_body = Build.plain build "filter_body" "function_body" in
  let filters =
    filter_header
    @ [ word "FILTER"
      ; word "ACCEPT"
      ; word "REJECT"
      ; filter_body
      ; rule "cmd" "break_command var_list_r ';'" ~action:"$$ = f_print($2, !!$2, $1);"
      ; rule "break_command" "ACCEPT" ~action:"$$ = F_ACCEPT;"
      ; rule "break_command" "REJECT" ~action:"$$ = F_REJECT;"
      ]
  in
  let syntax =
    { fn =
        function_header
        @ parameters
        @ [ rule "function_type" "" ~action:"$$ = T_VOID;" ]
        @ returns
    ; filter = filter_header @ [ filter_body ]
    ; parameter
    ; body
    ; commands = rule "cmds" "" ~action:"$$ = NULL;" :: commands
    }
  in
  syntax, functions @ common, filters @ common
;;
