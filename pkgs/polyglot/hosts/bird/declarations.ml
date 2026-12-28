open Polyglot
open Schema

(* the grammar supplies every expression, type and command. Only the
   declaration boundary and its ordered lists are projected here *)
type declaration =
  | Define
  | Function
  | Filter

let name = function
  | Define -> "define"
  | Function -> "function"
  | Filter -> "filter"
;;

(* an integer definition has its own form, which ranges can check *)
let id = function
  | Define -> "syntax-define"
  | kind -> name kind
;;

let layout kind =
  let parameters separator terminator =
    Series { scope = "parameter"; separator; terminator }
  in
  let body args header =
    ( args
      @ [ "vars", optional ~prefix:"\n" (parameters "\n" ";")
        ; "exec", Series { scope = "instruction"; separator = "\n"; terminator = "" }
        ]
    , header @ [ Argument "vars"; Literal " {\n"; Argument "exec"; Literal "\n}" ] )
  in
  let args, emit =
    match kind with
    | Define ->
      [ "value", Syntax "term" ], [ Literal " = "; Argument "value"; Literal ";" ]
    | Function ->
      body
        [ "args", optional (parameters "; " "")
        ; "return", optional ~prefix:" -> " (Syntax "type")
        ]
        [ Literal "("; Argument "args"; Literal ")"; Argument "return" ]
    | Filter -> body [] []
  in
  ( Some "name"
  , ("name", identifier ()) :: args
  , Literal (name kind ^ " ") :: Argument "name" :: emit )
;;

let binding =
  ( [ "type", Syntax "type"; "name", identifier () ]
  , [ Argument "type"; Literal " "; Argument "name" ] )
;;

let derive build (evidence : Evidence.t) (syntax : Functions.syntax) ~manual ~root =
  let rule = Build.rule build in
  let named kind origins =
    let identity, args, emit = layout kind in
    let word = name kind in
    let review =
      match kind with
      | Define -> "BIRD evaluates this term. Use define for a checked integer reference."
      | Function | Filter ->
        "Commands run in list order. BIRD checks the types and control flow."
    in
    let origins =
      origins
      @ [ Functions.keyword build (String.uppercase_ascii word)
        ; rule "symbol" "CF_SYM_UNDEFINED"
        ]
      @ evidence.bounds
      @ root
    in
    form
      ?identity
      ~cardinality:Many
      ~review
      ~docs:(manual ("opt-" ^ word))
      ~origins
      (id kind)
      args
      emit
  in
  let define = named Define [ Scalars.definition build; rule "conf" "definition" ] in
  let local = rule "function_vars" "function_vars type symbol ';'" in
  let body = syntax.body @ [ local ] @ syntax.commands in
  let fn = named Function (syntax.fn @ body) in
  let filter = named Filter (syntax.filter @ body) in
  let helper id name origins (args, emit) =
    { id; forms = [ form name ~origins args emit ] }
  in
  ( define
  , fn
  , filter
  , [ helper "parameter" "binding" ([ syntax.parameter; local ] @ evidence.bounds) binding
    ; helper
        "instruction"
        "command"
        syntax.commands
        ([ "value", Syntax "cmd_var" ], [ Argument "value" ])
    ] )
;;
