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

let id kind = "syntax-" ^ name kind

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

let parameter =
  ( "parameter"
  , "binding"
  , [ "type", Syntax "type"; "name", identifier () ]
  , [ Argument "type"; Literal " "; Argument "name" ] )
;;

let instruction =
  "instruction", "command", [ "value", Syntax "cmd_var" ], [ Argument "value" ]
;;

let supports scopes =
  let helper (id, name, args, emit) =
    List.exists
      (fun s ->
         s.id = id
         &&
         match s.forms with
         | [ f ] -> f.name = name && f.args = args && f.emit = emit
         | _ -> false)
      scopes
  in
  helper parameter && helper instruction
;;

let derive build (evidence : Evidence.t) ~manual ~root =
  let rule = Build.rule build in
  let named kind origins =
    let identity, args, emit = layout kind in
    let word = name kind in
    let review =
      match kind with
      | Define -> "BIRD evaluates this term. Use define for a checked integer reference."
      | Function | Filter ->
        "Commands run in list order. BIRD checks the types and control flow. Use order \
         for dependencies inside grammar trees."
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
  let argument = rule "function_argsn" "function_argsn type symbol ';'" in
  let variable = rule "function_vars" "function_vars type symbol ';'" in
  let commands =
    [ rule "cmds" ""
    ; rule "cmds" "cmds_int"
    ; rule "cmds_int" "cmd_prep"
    ; rule "cmds_int" "cmds_int cmd_prep"
    ; rule "cmd_prep" "cmd_var"
    ]
  in
  let body =
    [ rule "function_body" "function_vars '{' cmds '}'"
    ; rule "function_vars" ""
    ; variable
    ]
    @ commands
  in
  let fn =
    named
      Function
      ([ rule
           "function_def"
           "FUNCTION symbol $@ function_args function_type $@ function_body"
       ; rule "conf" "function_def"
       ; rule "function_args" "'(' ')'"
       ; rule "function_args" "'(' function_argsn type symbol ')'"
       ; rule "function_argsn" ""
       ; argument
       ; rule "function_type" ""
       ; rule "function_type" "IMP type"
       ; Lexer.implication evidence.lexer
       ]
       @ body)
  in
  let filter =
    named
      Filter
      ([ rule "filter_def" "FILTER symbol $@ filter_body"
       ; rule "conf" "filter_def"
       ; rule "filter_body" "function_body"
       ]
       @ body)
  in
  let helper (id, name, args, emit) origins =
    { id; forms = [ form name ~origins args emit ] }
  in
  ( define
  , fn
  , filter
  , [ helper parameter ([ argument; variable ] @ evidence.bounds)
    ; helper instruction commands
    ] )
;;

(* only the header and explicit declarations are known outside the command trees *)
let signature (entry : Document.occurrence) =
  let open Document in
  let names slot =
    let name x =
      match List.assoc_opt "name" x.args with
      | Some (Identifier s) -> Some s
      | _ -> None
    in
    match List.assoc_opt slot entry.args with
    | Some (Series { entries; _ }) -> List.filter_map name entries
    | _ -> []
  in
  match entry.form.name with
  | "syntax-function" | "syntax-filter" -> Some (names "args", names "vars")
  | _ -> None
;;
