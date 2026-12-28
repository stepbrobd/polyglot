include Schema_types

type t =
  { data : candidate
  ; syntax : Syntax.renderer option
  ; spell : string -> string option
  }

let origin ?column ?last path line =
  { path; line; last = Option.value ~default:line last; column }
;;

(* adjacent literals have a single spelling *)
let rec join = function
  | Literal a :: Literal b :: rest -> join (Literal (a ^ b) :: rest)
  | piece :: rest -> piece :: join rest
  | [] -> []
;;

let form
      ?identity
      ?assigns
      ?(cardinality = Optional)
      ?docs
      ?review
      ~origins
      name
      args
      emit
  =
  (* independent derivations can cite the same rule. keep the primary citation first *)
  let seen = Hashtbl.create 8 in
  let origins =
    List.filter
      (fun at ->
         if Hashtbl.mem seen at
         then false
         else (
           Hashtbl.add seen at ();
           true))
      origins
  in
  { name; args; identity; assigns; cardinality; emit = join emit; origins; docs; review }
;;

let data t = t.data

let render_syntax t ~at ~start value =
  match t.syntax with
  | Some syntax -> syntax.render ~at ~start value
  | None -> Source.fail "%s: missing grammar for %s" at start
;;

let optional ?(prefix = "") ?(suffix = "") item = Optional_arg { prefix; suffix; item }
let identifier ?max_length ?except () = Identifier { max_length; except }
let address ?(family = Both) ?prefix ?(zone = false) () = Ip { family; prefix; zone }
let form_id scope (form : form) = scope.id ^ "." ^ form.name

let find_scope t id =
  match List.find_opt (fun s -> s.id = id) t.scopes with
  | Some s -> s
  | None -> Source.fail "unknown scope %S in %s" id t.language
;;

let scope t id = find_scope t.data id

let select t id =
  Source.protect (fun () ->
    let root = (scope t id).id in
    { t with data = { t.data with root } })
;;

let fail = Source.fail

module Names = Set.Make (String)

let distinct what names =
  let add seen name =
    if Names.mem name seen then fail "duplicate %s %S" what name;
    Names.add name seen
  in
  ignore (List.fold_left add Names.empty names)
;;

let text what s =
  if String.trim s = "" || String.contains s '\000' || not (String.is_valid_utf_8 s)
  then fail "invalid %s %S" what s
;;

let word = Lexical.word

let spell ?except t name =
  match except, t.syntax with
  | Some id, Some syntax when syntax.reserved id name -> None
  | Some _, None -> None
  | _ -> t.spell name
;;

let spelling { pattern; quote } =
  let matches = Lexical.compile pattern in
  Option.iter
    (fun q ->
       if String.length q <> 1 || q.[0] <= ' ' || q.[0] > '~'
       then fail "invalid identifier delimiter")
    quote;
  fun name ->
    if name = "" || Option.exists (fun q -> String.contains name q.[0]) quote
    then None
    else if matches name
    then Some name
    else
      Option.bind quote (fun q ->
        let quoted = q ^ name ^ q in
        if matches quoted then Some quoted else None)
;;

let name what s =
  if (not (word s)) || String.contains s '.' then fail "invalid %s %S" what s
;;

let check_origin t at o =
  if
    (not (List.mem_assoc o.path t.files))
    || o.line <= 0
    || o.last < o.line
    || Option.fold ~none:false ~some:(fun c -> c < 1) o.column
  then fail "%s has invalid source %s:%d-%d" at o.path o.line o.last
;;

let check_tokens at tokens =
  if tokens = [] || not (List.for_all word tokens) then fail "%s has invalid tokens" at;
  distinct (at ^ " token") tokens
;;

let rec check_kind at = function
  | Optional_arg { prefix; suffix; item } ->
    let check side value =
      if String.contains value '\000' || not (String.is_valid_utf_8 value)
      then fail "%s has an invalid argument %s" at side
    in
    check "prefix" prefix;
    check "suffix" suffix;
    (match item with
     | Optional_arg _ | Block _ | Parameters | Locals | Commands _ ->
       fail "%s requires an optional value or choice" at
     | _ -> check_kind at item)
  | Or_token { item; tokens } ->
    if tokens = [] || not (List.for_all (fun t -> word t || t = "*") tokens)
    then fail "%s has invalid alternatives" at;
    let exclude matches =
      if List.exists matches tokens then fail "%s has overlapping token alternatives" at;
      tokens
    in
    let disjoint =
      match item with
      | Variant _ | Syntax _ -> tokens
      | Boolean { yes; no } -> yes :: no :: tokens
      | Ip { family; prefix; zone } -> exclude (Lexical.address ~family ~zone ~prefix)
      | Integer ranges | Integer_expr ranges ->
        exclude (fun s ->
          match Int64.of_string_opt s with
          | Some n when Int64.to_string n = s ->
            List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges
          | _ -> false)
      | Lexeme pattern -> exclude (Lexical.compile pattern)
      | _ -> fail "%s has an unsupported value type for token alternatives" at
    in
    distinct (at ^ " alternative") disjoint;
    check_kind at item
  | Integer_expr ranges | Integer ranges ->
    let check prev (lo, hi) =
      if lo > hi || Option.fold ~none:false ~some:(fun p -> lo <= p) prev
      then fail "%s has reversed, overlapping or unsorted intervals" at;
      Some hi
    in
    if ranges = [] then fail "%s has no interval" at;
    ignore (List.fold_left check None ranges)
  | Boolean { yes; no } -> check_tokens at [ yes; no ]
  | Enum tokens -> check_tokens at tokens
  | Symbol targets ->
    if targets = [] then fail "%s has no symbol targets" at;
    distinct (at ^ " symbol target") targets
  | Identifier { max_length = Some n; _ } when n < 1 ->
    fail "%s has an invalid identifier limit" at
  | Identifier _ -> ()
  | Quoted { min_length; max_length; forbid } ->
    if min_length < 0 || max_length < min_length then fail "%s has invalid text bounds" at;
    if not (String.for_all (fun c -> c >= ' ' && c <= '~' && c <> '"') forbid)
    then fail "%s has invalid excluded characters" at
  | Series { separator; terminator; _ } ->
    let valid s = (not (String.contains s '\000')) && String.is_valid_utf_8 s in
    if (not (valid separator && valid terminator)) || (separator = "" && terminator = "")
    then fail "%s has invalid list punctuation" at
  | Lexeme pattern | Escaped (Some pattern) ->
    text "lexeme pattern" pattern;
    let (_ : string -> bool) = Lexical.compile pattern in
    ()
  | Syntax id -> text "syntax start" id
  | Ip { family = V6; prefix = Some Compact; _ } ->
    fail "%s allows compact prefixes only for IPv4" at
  | Ip { family = V4; zone = true; _ } ->
    fail "%s does not allow zones on IPv4 addresses" at
  | Word
  | Escaped None
  | Braced | Ip _ | Block _ | Variant _ | Parameters | Locals | Commands _ -> ()
;;

let check_template id declared emit =
  let slots =
    List.filter_map
      (function
        | Argument arg -> Some arg
        | Literal s ->
          if String.contains s '\000' || not (String.is_valid_utf_8 s)
          then fail "%s has an invalid literal" id;
          None)
      emit
  in
  if
    not
      (List.exists
         (function
           | Literal s -> String.trim s <> ""
           | _ -> true)
         emit)
  then fail "%s has an empty template" id;
  if not (Polyglot_extracted.Template.complete String.equal declared slots)
  then
    fail
      "%s must use each argument once, got [%s] for [%s]"
      id
      (String.concat ", " slots)
      (String.concat ", " declared)
;;

let check_program spell p =
  if p.minimum > p.maximum then fail "invalid program integer range";
  if not (word p.scalar) then fail "invalid program scalar";
  let keys label fields =
    let keys = List.map fst fields in
    distinct label keys;
    List.iter (name label) keys
  in
  keys "operator" p.operators;
  keys "attribute" p.attributes;
  keys "exit" p.exits;
  List.iter
    (fun (key, (op : operator)) ->
       if List.mem key [ "attribute"; "call" ] then fail "reserved operator %S" key;
       check_template key [ "left"; "right" ] op.emit)
    p.operators;
  List.iter
    (fun (key, _) -> if spell key <> Some key then fail "invalid attribute %S" key)
    p.attributes;
  List.iter (fun (key, code) -> text key code) p.exits;
  List.iter
    (fun sep ->
       if String.contains sep '\000' || not (String.is_valid_utf_8 sep)
       then fail "invalid program separator")
    [ p.parameter_sep; p.statement_sep; p.call_sep ];
  check_template "parameter" [ "type"; "name" ] p.parameter;
  check_template "local" [ "type"; "name" ] p.local;
  check_template "assign" [ "target"; "value" ] p.assign;
  check_template "return_value" [ "value" ] p.return_value;
  check_template "call" [ "name"; "args" ] p.call
;;

let check_form t scope (f : form) =
  let id = form_id scope f in
  name "form" f.name;
  if f.origins = [] then fail "%s has no source" id;
  List.iter (check_origin t id) f.origins;
  Option.iter
    (fun doc ->
       text "documentation" doc.text;
       text "manual anchor" doc.anchor;
       check_origin t id doc.origin)
    f.docs;
  Option.iter (text "review") f.review;
  Option.iter
    (fun field ->
       name "assignment" field;
       if f.identity <> None then fail "%s requires an unnamed assignment" id)
    f.assigns;
  let declared = List.map fst f.args in
  distinct (id ^ " argument") declared;
  List.iter
    (fun (arg, kind) ->
       name "argument" arg;
       check_kind (id ^ "." ^ arg) kind)
    f.args;
  Option.iter
    (fun key ->
       match List.assoc_opt key f.args with
       | Some (Identifier _ | Word | Escaped _) -> ()
       | _ -> fail "%s identity %s must name an identifier, word or escaped string" id key)
    f.identity;
  let roles =
    List.filter_map
      (function
        | _, Parameters -> Some "parameters"
        | _, Locals -> Some "locals"
        | _, Commands finish ->
          (match finish, t.program with
           | Decision, Some { exits = []; _ } -> fail "%s has no decisions" id
           | _ -> ());
          Some "commands"
        | _ -> None)
      f.args
  in
  if roles <> []
  then (
    distinct (id ^ " program role") roles;
    if Option.is_none t.program then fail "%s needs a program specification" id;
    if not (List.mem "commands" roles) then fail "%s has no commands" id);
  check_template id declared f.emit
;;

let check_scopes t =
  distinct "scope" (List.map (fun s -> s.id) t.scopes);
  ignore (find_scope t t.root);
  let declarations =
    List.concat_map
      (fun s ->
         List.filter_map
           (fun (f : form) -> Option.map (fun _ -> form_id s f) f.identity)
           s.forms)
      t.scopes
    |> Names.of_list
  in
  let choice id =
    let variants = (find_scope t id).forms in
    if variants = [] then fail "empty variant scope %s" id;
    List.iter
      (fun (f : form) ->
         if
           f.cardinality <> Optional
           || Option.is_some f.identity
           || Option.is_some f.assigns
         then fail "%s.%s cannot be a variant" id f.name;
         List.iter
           (function
             | _, (Block _ | Parameters | Locals | Commands _) ->
               fail "%s.%s requires scalar or tagged fields" id f.name
             | _ -> ())
           f.args)
      variants
  in
  (* a series may be empty. Every required child of a productive alternative must terminate *)
  let rec productive seen id =
    (not (Names.mem id seen))
    && List.exists
         (fun f ->
            List.for_all
              (function
                | _, Variant child -> productive (Names.add id seen) child
                | _ -> true)
              f.args)
         (find_scope t id).forms
  in
  let rec visit path done_ s =
    if Names.mem s.id path then fail "cyclic block reference at %s" s.id;
    if Names.mem s.id done_
    then done_
    else (
      let path = Names.add s.id path in
      List.iter (name "scope component") (String.split_on_char '.' s.id);
      distinct (s.id ^ " form") (List.map (fun (f : form) -> f.name) s.forms);
      List.iter (check_form t s) s.forms;
      let rec edge seen = function
        | key, (Optional_arg { item; _ } | Or_token { item; _ }) -> edge seen (key, item)
        | _, Block id -> visit path seen (find_scope t id)
        | _, (Variant id | Series { scope = id; _ }) ->
          choice id;
          if not (productive Names.empty id) then fail "unproductive variant scope %s" id;
          seen
        | key, Symbol targets ->
          List.iter
            (fun target ->
               if not (Names.mem target declarations)
               then fail "%s.%s references missing declaration %s" s.id key target)
            targets;
          seen
        | _ -> seen
      in
      List.fold_left
        (fun seen f -> List.fold_left edge seen f.args)
        (Names.add s.id done_)
        s.forms)
  in
  ignore (List.fold_left (visit Names.empty) Names.empty t.scopes)
;;

let check_sources url files =
  Option.iter (text "source URL") url;
  distinct "path" (List.map fst files);
  List.iter
    (fun (path, hash) ->
       Source.check_path path;
       if
         String.length hash <> 64
         || not
              (String.for_all
                 (function
                   | '0' .. '9' | 'a' .. 'f' -> true
                   | _ -> false)
                 hash)
       then fail "invalid SHA-256 for %s" path)
    files
;;

let check t =
  Source.protect (fun () ->
    name "language" t.language;
    text "version" t.version;
    text "compiler version" t.compiler;
    check_sources t.url t.files;
    check_scopes t;
    let rec uses_identifier = function
      | Optional_arg { item; _ } | Or_token { item; _ } -> uses_identifier item
      | Identifier _ | Symbol _ | Integer_expr _ -> true
      | _ -> false
    in
    let needs_names =
      Option.is_some t.program
      || List.exists
           (fun s ->
              List.exists
                (fun f -> List.exists (fun (_, k) -> uses_identifier k) f.args)
                s.forms)
           t.scopes
    in
    let spell =
      match needs_names, t.identifier with
      | true, Some spec -> spelling spec
      | true, None -> fail "missing identifier syntax"
      | false, Some _ -> fail "unused identifier syntax"
      | false, None -> Fun.const None
    in
    Option.iter (check_program spell) t.program;
    Option.iter (fun id -> ignore (find_scope t id)) t.resolve;
    List.iter
      (fun e ->
         let s = find_scope t e.scope in
         text "exclusion name" e.name;
         text "exclusion reason" e.reason;
         if e.count <= 0 then fail "invalid exclusion count for %s" e.name;
         if List.exists (fun (f : form) -> f.name = e.name) s.forms
         then fail "%s.%s both selected and excluded" e.scope e.name;
         check_origin t e.name e.origin)
      t.excluded;
    let rec start = function
      | Syntax id -> Some (Either.Left id)
      | Identifier { except = Some id; _ } -> Some (Either.Right id)
      | Optional_arg { item; _ } | Or_token { item; _ } -> start item
      | _ -> None
    in
    let starts, reserved =
      List.concat_map
        (fun s ->
           List.concat_map
             (fun (f : form) -> List.filter_map (fun (_, kind) -> start kind) f.args)
             s.forms)
        t.scopes
      |> List.partition_map Fun.id
    in
    let reserved = List.sort_uniq String.compare reserved in
    let starts = reserved @ starts in
    let syntax =
      match starts, t.grammar with
      | [], None -> None
      | _, None -> fail "missing grammar for syntax arguments"
      | [], Some _ -> fail "unused grammar"
      | _, Some g -> Some (Syntax.compile ~check:(check_origin t) ~starts ~reserved g)
    in
    let data =
      { t with
        files = List.sort compare t.files
      ; grammar =
          Option.map
            (fun g ->
               { tokens = List.sort compare g.tokens; rules = List.sort compare g.rules })
            t.grammar
      ; program =
          Option.map
            (fun p ->
               { p with
                 operators = List.sort compare p.operators
               ; attributes = List.sort compare p.attributes
               ; exits = List.sort compare p.exits
               })
            t.program
      ; scopes = List.sort (fun a b -> String.compare a.id b.id) t.scopes
      }
    in
    { data; syntax; spell })
;;
