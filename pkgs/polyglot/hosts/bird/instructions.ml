open Polyglot
open Polyglot_bison

(* the parser builds a filter from instructions. Their generated constructors check the static
   types of the operands and state the type of the result *)
let path = "obj/filter/inst-gen.c"
let definitions = "filter/f-inst.c"
let names = "filter/data.c"

type instruction =
  { args : string option list
  ; result : string option
  ; origin : Schema.origin option
  }

type t =
  { types : (string * string) list
  ; constructors : (string * instruction) list
  ; methods : (string * instruction) list
  }

let matches pattern text = Re.all (Re.Perl.compile_pat ~opts:[ `Multiline ] pattern) text
let get = Re.Group.get

(* the names that BIRD prints. BIRD 2 names the sets outside its table *)
let read_types source =
  let text =
    Polyglot_c.active ~keep_literals:true ~path:names (Source.read source names)
  in
  let sets = {|\(\(t == (T_SET)\) \|\| \(t == (T_PREFIX_SET)\)\)\s*return "(set)";|} in
  let table =
    List.map (fun g -> get g 1) (matches {|\bf_type_str\[\] = \{([^{}]*)\};|} text)
  in
  List.map
    (fun g -> get g 1, get g 2)
    (matches {|^\s*\[(T_[A-Z0-9_]+)\]\s*=\s*"([^"]+)",|} (String.concat "" table))
  @ List.concat_map (fun g -> [ get g 1, get g 3; get g 2, get g 3 ]) (matches sets text)
;;

(* blank the contents of nested blocks in a function body and its preprocessor lines *)
let outer body =
  let depth = ref 0 in
  let keep = function
    | '{' ->
      incr depth;
      '{'
    | '}' ->
      decr depth;
      '}'
    | c -> if !depth > 1 then ' ' else c
  in
  Re.replace_string (Re.Perl.compile_pat ~opts:[ `Multiline ] {|^\s*#.*$|}) ~by:"" body
  |> String.map keep
;;

(* one unconditional statement states a type if the body has no similar one *)
let stated types ~similar statement body =
  match matches similar body, matches ({|[;}]\s*|} ^ statement) (outer body) with
  | [ _ ], [ g ] -> List.assoc_opt (get g 1) types
  | _ -> None
;;

let constructor types chunk =
  let header =
    {|^f_new_inst_(FI_[A-Za-z0-9_]+)\(enum f_instruction_code fi_code((\s*, [^,()]+)*)\s*\)|}
  in
  match matches header chunk with
  | [ g ] ->
    let stop = Re.Group.stop g 0 in
    let body = String.sub chunk stop (String.length chunk - stop) in
    let parameter text =
      match List.map String.trim (String.split_on_char '*' text) with
      | [ "struct f_inst"; name ] ->
        let mismatch = name ^ {|->type != \(|} in
        let promoted = {|f_const_promotion\(|} ^ name ^ {|, \([^()]+\)\)|} in
        stated
          types
          ~similar:mismatch
          (Printf.sprintf
             {|if \(%s->type && \(%s([^()]+)\)\) && !%s\)\s*cf_error\(|}
             name
             mismatch
             promoted)
          body
      | _ -> None
    in
    let line = {|^\s*#line ([0-9]+) "|} ^ definitions ^ {|"$|} in
    Some
      ( get g 1
      , { args = List.tl (String.split_on_char ',' (get g 2)) |> List.map parameter
        ; result = stated types ~similar:"what->type =" "what->type = ([^;]+);" body
        ; origin =
            List.nth_opt (matches line body) 0
            |> Option.map (fun g -> Schema.origin definitions (int_of_string (get g 1)))
        } )
  | _ -> None
;;

(* a registration has the types of the receiver and the arguments *)
let registrations types constructors text =
  let pattern =
    {|method->new_inst = f_new_method_(FI_[A-Za-z0-9_]+);\s*method->arg_num = ([1-9][0-9]*);\s*((method->[^;]*;\s*)*)f_register_method\((T_[A-Z0-9_]+), "(!for_next|[A-Za-z_][A-Za-z0-9_]*)", method\);|}
  in
  let read g =
    let name = get g 6 in
    let checks =
      matches {|->args_type\[([0-9]+)\] = (T_[A-Z0-9_]+);|} (get g 3)
      |> List.map (fun g -> int_of_string (get g 1), get g 2)
    in
    let receiver = get g 5 in
    if Option.value ~default:receiver (List.assoc_opt 0 checks) <> receiver
    then Source.fail "%s: unexpected receiver of %s" path name;
    let checks = (0, receiver) :: checks in
    let arg i = Option.bind (List.assoc_opt i checks) (Fun.flip List.assoc_opt types) in
    let args = List.init (int_of_string (get g 2)) arg in
    let instruction = List.assoc_opt (get g 1) constructors in
    ( name
    , { args
      ; result = Option.bind instruction (fun i -> i.result)
      ; origin = Option.bind instruction (fun i -> i.origin)
      } )
  in
  let methods = List.map read (matches pattern text) in
  let missed pattern = List.compare_lengths (matches pattern text) methods <> 0 in
  if missed {|method->new_inst =|} || missed {|f_register_method\(T_|}
  then Source.fail "%s: unrecognized method registration" path;
  List.filter (fun (name, _) -> name <> "!for_next") methods
;;

let read source =
  (* the signatures cite this file *)
  ignore (Source.read source definitions);
  let types = read_types source in
  let text =
    Source.read source path
    |> Polyglot_c.active ~keep_literals:true ~path
    |> Re.replace_string (Re.Perl.compile_pat ~opts:[ `Multiline ] {|^#line.*$|}) ~by:""
  in
  let chunks = Re.split (Re.Perl.compile_pat {|#undef whati|}) text in
  let constructors = List.filter_map (constructor types) chunks in
  { types; constructors; methods = registrations types constructors text }
;;

let bare instruction = List.length instruction.args = 1

let spellings t =
  let names methods = List.sort_uniq String.compare (List.map fst methods) in
  match List.partition (fun (_, i) -> bare i) t.methods with
  | (_ :: _ as bare), (_ :: _ as args) -> names bare, names args
  | _ -> Source.fail "incomplete method table"
;;

(* a production states types if its action only builds one instruction or one constant *)
let production t (build : Build.t) (grammar : Schema.grammar) (a : Grammar.alternative) =
  let code = Build.code a.rule in
  let children types =
    List.mapi (fun i symbol -> i + 1, symbol) a.rule.rhs
    |> List.filter_map (fun (i, symbol) ->
      match List.assoc_opt symbol grammar.tokens with
      | Some (Fixed _) -> None
      | _ -> Some (List.assoc_opt ("$" ^ string_of_int i) types |> Option.join))
  in
  let call = {|^\$\$=f_new_inst\((FI_[A-Z0-9_]+),([^(){};]+)\);$|} in
  let constant =
    {|^\$\$=f_new_inst\(FI_CONSTANT,\(structf_val\)\{\.type=(T_[A-Z0-9_]+),[^;]*\}\);$|}
  in
  match matches call code, matches constant code with
  (* a midrule action can replace an operand *)
  | _ when a.rule.midrules <> [] -> None
  | [ g ], _ ->
    Option.bind
      (List.assoc_opt (get g 1) t.constructors)
      (fun instruction ->
         let operands = String.split_on_char ',' (get g 2) in
         if List.compare_lengths operands instruction.args <> 0
         then None
         else
           Some
             { instruction with args = children (List.combine operands instruction.args) })
  | _, [ g ] ->
    let origin = Some (Build.production_origin build.sources a.rule) in
    Some { args = children []; result = List.assoc_opt (get g 1) t.types; origin }
  | _ -> None
;;

let signatures t (build : Build.t) (grammar : Schema.grammar) =
  let signature symbol tag = function
    | { origin = Some origin; args; result }
      when List.exists Option.is_some (result :: args) ->
      Some { Schema.symbol; tag; args; result; origin }
    | _ -> None
  in
  let published (a : Grammar.alternative) =
    List.assoc_opt a.rule.lhs grammar.rules
    |> Option.fold ~none:false ~some:(List.exists (fun p -> p.Schema.tag = a.tag))
  in
  let productions =
    Grammar.alternatives build.rules
    |> List.filter published
    |> List.filter_map (fun a ->
      Option.bind (production t build grammar a) (signature a.rule.lhs a.tag))
  in
  let methods =
    List.filter_map
      (fun (name, i) ->
         let token = if bare i then "CF_SYM_METHOD_BARE" else "CF_SYM_METHOD_ARGS" in
         signature token name i)
      t.methods
  in
  List.sort_uniq compare (productions @ methods)
;;
