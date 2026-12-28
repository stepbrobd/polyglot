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

let definitions build ~wrapped =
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
    ; "this_function->function = $7;"
    ; "cf_pop_scope(new_config);"
    ]
    @ leave
    @ [ "this_function = NULL;" ]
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
  ( check
      "function_def"
      "FUNCTION symbol $@ function_args function_type $@ function_body"
      [ define; prototype ]
      finish
  , check "filter_def" "FILTER symbol $@ filter_body" [ begin_filter ] end_filter )
;;

type syntax =
  { fn : Schema.origin list
  ; filter : Schema.origin list
  ; parameter : Schema.origin
  ; body : Schema.origin list
  ; commands : Schema.origin list
  }

let read build (evidence : Evidence.t) =
  let rule = Build.rule build in
  let fn, filter = definitions build ~wrapped:(filter_symbol build = "symbol_known") in
  let parameter = rule "function_argsn" "function_argsn type symbol ';'" in
  { fn =
      fn
      @ [ rule "function_args" "'(' ')'"
        ; rule "function_args" "'(' function_argsn type symbol ')'"
        ; rule "function_argsn" ""
        ; parameter
        ; rule "function_type" "" ~action:"$$ = T_VOID;"
        ; rule "function_type" "IMP type" ~action:"$$ = $2;"
        ; Lexer.implication evidence.lexer
        ]
  ; filter = filter @ [ Build.plain build "filter_body" "function_body" ]
  ; parameter
  ; body =
      [ rule
          "function_body"
          "function_vars '{' cmds '}'"
          ~action:"$$ = f_linearize($3, 0);\n     $$->vars = $1;"
      ; rule "function_vars" "" ~action:"$$ = 0;"
      ]
  ; commands =
      [ rule "cmds" "" ~action:"$$ = NULL;"
      ; rule "cmds" "cmds_int" ~action:"$$ = $1.begin;"
      ; Build.plain build "cmds_int" "cmd_prep"
      ; rule "cmds_int" "cmds_int cmd_prep"
      ; rule "cmd_prep" "cmd_var"
      ; Build.plain build "cmd_var" "var"
      ; Build.plain build "cmd_var" "cmd"
      ]
  }
;;
