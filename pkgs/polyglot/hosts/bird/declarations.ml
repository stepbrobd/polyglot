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

let binding =
  ( [ "type", Syntax "type"; "name", identifier () ]
  , [ Argument "type"; Literal " "; Argument "name" ] )
;;

let parameter = "binding", binding
let command = "command", ([ "value", Syntax "cmd" ], [ Argument "value" ])

let variable =
  let args, emit = binding in
  ( "var"
  , ( args @ [ "value", optional ~prefix:" = " (Syntax "term") ]
    , emit @ [ Argument "value"; Literal ";" ] ) )
;;

let supports scopes =
  let helper id expected =
    let matches (f : form) = List.assoc_opt f.name expected = Some (f.args, f.emit) in
    List.exists
      (fun s ->
         s.id = id
         && List.compare_lengths s.forms expected = 0
         && List.for_all matches s.forms)
      scopes
  in
  helper "parameter" [ parameter ] && helper "instruction" [ command; variable ]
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
  let local = rule "function_vars" "function_vars type symbol ';'" in
  let commands =
    [ rule "cmds" ""
    ; rule "cmds" "cmds_int"
    ; rule "cmds_int" "cmd_prep"
    ; rule "cmds_int" "cmds_int cmd_prep"
    ; rule "cmd_prep" "cmd_var"
    ]
  in
  let body =
    [ rule "function_body" "function_vars '{' cmds '}'"; rule "function_vars" ""; local ]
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
  let helper (name, (args, emit)) origins = form name ~origins args emit in
  let alternatives lhs forms =
    if List.compare_lengths (Build.branches build lhs) forms <> 0
    then Source.fail "unexpected BIRD alternatives for %s" lhs;
    List.map (rule lhs) forms
  in
  let wrapper = alternatives "cmd_var" [ "cmd"; "var" ] in
  let vars = alternatives "var" [ "type symbol ';'"; "type symbol '=' term ';'" ] in
  ( define
  , fn
  , filter
  , [ { id = "parameter"
      ; forms = [ helper parameter ([ argument; local ] @ evidence.bounds) ]
      }
    ; { id = "instruction"
      ; forms =
          [ helper command (commands @ wrapper)
          ; helper variable (commands @ wrapper @ vars @ evidence.bounds)
          ]
      }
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
  | "syntax-function" | "syntax-filter" -> Some (names "args", names "vars" @ names "exec")
  | _ -> None
;;
