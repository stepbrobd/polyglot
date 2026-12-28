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

(* an operand without a complete model keeps its grammar tree *)
let number build ~integer rule slot =
  match Limits.stored build rule slot with
  | Some ((_ :: _ as ranges), at) ->
    let kind, origins = integer ranges in
    kind, at @ origins
  | _ -> Syntax "expr", []
;;

let operands source build evidence ~integer ~table =
  let boolean = lazy (switch build) in
  let ip = lazy (Evidence.addresses build evidence) in
  function
  | "bool" -> Some (fun _ _ -> Lazy.force boolean)
  | "ipa" -> Some (fun _ _ -> address (), Lazy.force ip)
  | "rtable" -> Some (fun _ _ -> table)
  | "text" -> Some (fun rule _ -> Limits.text source build evidence rule)
  | "expr" -> Some (number build ~integer)
  | "idval" ->
    let origins = [ Build.rule build "idval" "IP4"; evidence.Evidence.address ] in
    Some (fun _ _ -> address ~family:V4 (), origins)
  | _ -> None
;;

(* the first unconditional store identifies a shared destination, unless another operand
   has its own. Otherwise an action that names a single field writes it *)
let destination =
  let store =
    Re.Perl.compile_pat {|^(?:if\([^;]*\)cf_error\([^;]*\);)*(\w+)->(\w+)=[^=;]+;(.*)$|}
  in
  let operand = Re.Perl.compile_pat {|->\w+=[^=;]*\$|} in
  let named = Re.Perl.compile_pat {|([A-Z0-9_]+_CFG)->(\w+)|} in
  let target m = Re.Group.get m 1, Re.Group.get m 2 in
  fun build rule ->
    let code = Build.code rule in
    match Re.exec_opt store code with
    | _ when not (Limits.faithful build rule) -> None
    | Some m -> if Re.execp operand (Re.Group.get m 3) then None else Some (target m)
    | None ->
      (match Re.all named code |> List.map target |> List.sort_uniq compare with
       | [ target ] -> Some target
       | _ -> None)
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
        let emit = List.rev (if terminated then emit else Literal ";" :: emit) in
        let review = Limits.description rule name in
        Some
          (form
             ?assigns:(Option.map snd (destination build rule))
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
