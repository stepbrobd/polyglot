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

(* the host checks what a declaration does, so its production is enough *)
let declaration build nonterminal rhs =
  [ Build.rule build nonterminal rhs; Build.plain build "conf" nonterminal ]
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
  let parameter = rule "function_argsn" "function_argsn type symbol ';'" in
  { fn =
      declaration
        build
        "function_def"
        "FUNCTION symbol $@ function_args function_type $@ function_body"
      @ [ rule "function_args" "'(' ')'"
        ; rule "function_args" "'(' function_argsn type symbol ')'"
        ; rule "function_argsn" ""
        ; parameter
        ; rule "function_type" "" ~action:"$$ = T_VOID;"
        ; rule "function_type" "IMP type" ~action:"$$ = $2;"
        ; Lexer.implication evidence.lexer
        ]
  ; filter =
      declaration build "filter_def" "FILTER symbol $@ filter_body"
      @ [ Build.plain build "filter_body" "function_body" ]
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
