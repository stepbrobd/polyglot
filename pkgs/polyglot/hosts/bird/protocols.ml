open Polyglot
open Polyglot_bison
open Schema

type t =
  { words : string list
  ; id : string
  ; sequence : string
  ; origins : origin list
  }

let rules build name =
  List.filter_map
    (fun ((r : Grammar.rule), active) -> if active && r.lhs = name then Some r else None)
    build.Build.rules
;;

let checked build rule =
  Build.check build rule;
  rule.Grammar.origin
;;

let headers build =
  let header (proto : Grammar.rule) =
    let block =
      match proto.rhs with
      | [ block ] | [ block; "'}'" ] -> block
      | _ -> Source.fail "unknown BIRD protocol block %s" (Grammar.describe proto)
    in
    (* the opening brace can belong to the base of a left-recursive rule *)
    let opening (r : Grammar.rule) =
      let found start sequence inner_name origins =
        Some (start, sequence, inner_name, checked build r :: origins)
      in
      match proto.rhs, r.rhs with
      | [ _; "'}'" ], [ start; "proto_name"; "'{'" ] -> found start block false []
      | [ _; "'}'" ], [ start; "'{'" ] -> found start block true []
      | [ _ ], [ start; "proto_name"; "'{'"; sequence; "'}'" ] ->
        found start sequence false [ Build.rule build sequence "" ]
      | _ -> None
    in
    let start, sequence, inner_name, origins =
      rules build block |> List.filter_map opening |> Build.unique (block ^ " opening")
    in
    let start = rules build start |> Build.unique start in
    let origins = checked build proto :: checked build start :: origins in
    let variant origins tokens =
      if tokens = [] then Source.fail "empty BIRD protocol variant in %s" start.lhs;
      let words, spellings = List.split (List.map (Build.keyword build) tokens) in
      { words; id = String.concat "" words; sequence; origins = origins @ spellings }
    in
    match start.rhs, inner_name with
    | [ "proto_start"; token ], false | [ "proto_start"; token; "$@"; "proto_name" ], true
      ->
      (match rules build token with
       | [] -> [ variant origins [ token ] ]
       | choices ->
         List.map
           (fun (r : Grammar.rule) -> variant (checked build r :: origins) r.rhs)
           choices)
    | _ -> Source.fail "unknown BIRD protocol header %s" (Grammar.describe start)
  in
  List.concat_map header (rules build "proto")
;;

let features rules =
  List.filter_map
    (function
      | { Grammar.rhs = "proto_start" :: token :: _; origin; _ }, true ->
        (match String.split_on_char '/' origin.path with
         | [ "proto"; family; "config.Y" ] -> Some family
         | _ -> Some (String.lowercase_ascii token))
      | _ -> None)
    rules
  |> List.sort_uniq String.compare
;;

let implementation = function
  | "direct" -> "nest/rt-dev.c", "device"
  | "kernel" -> "sysdep/unix/krt.c", "unix_kernel"
  | "device" -> "sysdep/unix/krt.c", "unix_iface"
  | word -> Printf.sprintf "proto/%s/%s.c" word word, word
;;

(* BIRD rejects FROM when the protocol has no copy callback *)
let copy source word =
  let file, name = implementation word in
  let start = "struct protocol proto_" ^ name ^ " = {" in
  let lines = Source.read source file |> Build.lines |> List.map String.trim in
  let first =
    List.mapi (fun n line -> n + 1, line) lines
    |> List.filter_map (fun (n, line) -> if line = start then Some n else None)
    |> Build.unique start
  in
  let hook = Re.Perl.compile_pat {|^\.copy_config\s*=\s*[a-z_][a-z0-9_]*,?$|} in
  let rec scan line = function
    | [] -> Source.fail "unterminated %s in %s" start file
    | "};" :: _ -> None
    | field :: _ when Re.execp hook field -> Some (origin file first ~last:line)
    | field :: _ when String.starts_with ~prefix:".copy_config" field ->
      Source.fail "unexpected BIRD copy callback at %s:%d" file line
    | _ :: rest -> scan (line + 1) rest
  in
  scan (first + 1) (List.drop first lines)
;;

let body build (evidence : Evidence.t) ~integer =
  let boolean = lazy (Scalars.switch build) in
  let ip = lazy (Evidence.addresses build evidence) in
  let text = lazy [ Build.plain build "text" "TEXT"; evidence.quoted ] in
  let scalar = function
    | "expr" -> Some (integer Scalars.uint32)
    | "bool" -> Some (Lazy.force boolean)
    | "ipa" -> Some (address (), Lazy.force ip)
    | "text" -> Some (Quoted { allow_backslash = true; nonempty = false }, Lazy.force text)
    | "rtable" ->
      Some
        ( Identifier { max_length = evidence.max_length }
        , Build.rule build "rtable" "CF_SYM_KNOWN" :: evidence.bounds )
    | _ -> None
  in
  let keyword token = List.exists (fun (t, _, _) -> token = t) build.Build.keywords in
  (* a leading assignment identifies one shared destination *)
  let assignment = Re.Perl.compile_pat {|^(\w+)->(\w+)\s*=\s*[^=;]+;|} in
  let field rule origins tokens =
    let rec parts names args emit sources = function
      | [] when names <> [] ->
        let name = String.concat "-" (List.rev names) in
        let assigns =
          Option.bind rule.Grammar.action (Re.exec_opt assignment)
          |> Option.map (fun m -> Re.Group.get m 1 ^ "_" ^ Re.Group.get m 2)
        in
        let emit = List.rev (Literal ";" :: emit) in
        Some (form ?assigns ~origins:(sources @ evidence.word) name (List.rev args) emit)
      | [] -> None
      | token :: rest ->
        let sep = if emit = [] || token = "','" then emit else Literal " " :: emit in
        if keyword token
        then (
          let word, at = Build.keyword build token in
          parts (word :: names) args (Literal word :: sep) (sources @ [ at ]) rest)
        else if token = "','"
        then parts names args (Literal "," :: sep) sources rest
        else
          Option.bind (scalar token) (fun (kind, evidence) ->
            let name =
              match args, emit with
              | [], _ when token = "bool" && rest <> [] -> "enabled"
              | [], _ -> "value"
              | _, Literal name :: _ when Schema.word name -> name
              | _ -> "value" ^ string_of_int (List.length args + 1)
            in
            parts
              names
              ((name, kind) :: args)
              (Argument name :: sep)
              (sources @ evidence)
              rest)
    in
    parts [] [] [] origins tokens
  in
  let rec expand seen parents (rule : Grammar.rule) tokens =
    let origins = checked build rule :: parents in
    match tokens with
    | [ child ]
      when (not (List.mem child seen)) && (not (keyword child)) && scalar child = None ->
      rules build child
      |> List.concat_map (fun (r : Grammar.rule) ->
        expand (child :: seen) origins r r.rhs)
    | [ start; "channel_opt_list"; "channel_end" ]
      when List.exists
             (fun (r : Grammar.rule) -> r.rhs = [ "net_type_base" ])
             (rules build start) ->
      let origins =
        [ Build.rule build start "net_type_base"
        ; Build.rule build "channel_opt_list" "'{' channel_opts '}'"
        ; Build.rule build "channel_opts" ""
        ; Build.rule build "channel_opts" "channel_opts channel_item ';'"
        ; Build.rule build "channel_end" ""
        ]
        @ origins
        @ evidence.word
      in
      rules build "net_type_base"
      |> List.map (fun (r : Grammar.rule) ->
        let words, spellings = List.split (List.map (Build.keyword build) r.rhs) in
        form
          ~origins:((checked build r :: spellings) @ origins)
          ~review:"BIRD checks the channel family against the protocol and its table."
          (String.concat "-" words)
          [ "value", Block "channel" ]
          [ Literal (String.concat " " words ^ " {\n"); Argument "value"; Literal "\n};" ])
    | [ start; "'{'"; options; "'}'" ] ->
      rules build start
      |> List.filter_map (fun (r : Grammar.rule) ->
        match r.rhs with
        | [ token; "idval" ] when keyword token ->
          let name, at = Build.keyword build token in
          let origins =
            [ checked build r
            ; Build.rule build options ""
            ; Build.rule build "idval" "NUM"
            ; at
            ; evidence.number
            ]
            @ origins
            @ evidence.word
          in
          Some
            (form
               ~origins
               ~cardinality:Many
               ~review:"Numeric IDs with empty option blocks."
               name
               [ "value", Integer Scalars.uint32 ]
               [ Literal (name ^ " "); Argument "value"; Literal " { };" ])
        | _ -> None)
    | _ -> Option.to_list (field rule origins tokens)
  in
  fun sequence ->
    let statement (r : Grammar.rule) =
      match r.rhs with
      | left :: tail when left = sequence ->
        (match List.rev tail with
         | "';'" :: rest -> expand [ sequence ] [] r (List.rev rest)
         | _ -> [])
      | _ -> []
    in
    let forms = List.concat_map statement (rules build sequence) in
    List.map
      (fun (f : form) ->
         if
           f.args = []
           && List.exists
                (fun (other : form) -> other.name = f.name && other.args <> [])
                forms
         then { f with name = f.name ^ "-default" }
         else f)
      forms
;;
