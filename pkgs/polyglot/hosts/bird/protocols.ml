open Polyglot
open Polyglot_bison
open Schema

type t =
  { words : string list
  ; id : string
  ; sequence : string
  ; network : string option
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

let initial_network (start : Grammar.rule) variant =
  let action = Option.value ~default:"" start.action |> Grammar.c_code in
  let assign = Re.Perl.compile_pat {|this_proto->net_type\s*=\s*([^;]+);|} in
  let fail () = Source.fail "unknown initial network in %s" (Grammar.describe start) in
  match Re.all assign action with
  | [] -> None
  | [ m ] ->
    let symbol code =
      if code = "0"
      then None
      else if String.starts_with ~prefix:"NET_" code
      then Some code
      else fail ()
    in
    (match Re.split (Re.Perl.compile_pat {|\s+|}) (Re.Group.get m 1) with
     | [ net ] -> symbol net
     | [ "$2"; "?"; yes; ":"; no ] ->
       (match variant with
        | Some "$$ = 1;" -> symbol yes
        | Some "$$ = 0;" -> symbol no
        | _ -> fail ())
     | _ -> fail ())
  | _ -> fail ()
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
    let variant action origins tokens =
      if tokens = [] then Source.fail "empty BIRD protocol variant in %s" start.lhs;
      let words, spellings = List.split (List.map (Build.keyword build) tokens) in
      { words
      ; id = String.concat "" words
      ; sequence
      ; network = initial_network start action
      ; origins = origins @ spellings
      }
    in
    match start.rhs, inner_name with
    | [ "proto_start"; token ], false | [ "proto_start"; token; "$@"; "proto_name" ], true
      ->
      (match rules build token with
       | [] -> [ variant None origins [ token ] ]
       | choices ->
         List.map
           (fun (r : Grammar.rule) -> variant r.action (checked build r :: origins) r.rhs)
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

let body source build (evidence : Evidence.t) ~integer ~table ~channels (proto : t) =
  let channel = lazy (channels (List.hd proto.words)) in
  let boolean = lazy (Scalars.switch build) in
  let ip = lazy (Evidence.addresses build evidence) in
  let text = lazy [ Build.plain build "text" "TEXT"; evidence.quoted ] in
  let scalar = function
    | "bool" -> Some (Lazy.force boolean)
    | "ipa" -> Some (address (), Lazy.force ip)
    | "text" -> Some (Quoted { allow_backslash = true; nonempty = false }, Lazy.force text)
    | "rtable" -> Some table
    | _ -> None
  in
  let keyword token = List.exists (fun (t, _, _) -> token = t) build.Build.keywords in
  (* a leading assignment identifies one shared destination *)
  let assignment = Re.Perl.compile_pat {|^(\w+)->(\w+)\s*=\s*[^=;]+;|} in
  let field (rule : Grammar.rule) origins tokens =
    let arg rest token =
      if token <> "expr"
      then scalar token
      else (
        let last = List.length rule.rhs - if rule.rhs = tokens then 0 else 1 in
        let slot = last - List.length rest in
        let ranges, at = Limits.integer source rule slot in
        let kind, origins = integer ranges in
        Some (kind, at @ origins))
    in
    let rec parts names args emit sources = function
      | [] when names <> [] ->
        let name = String.concat "-" (List.rev names) in
        let assigns =
          Option.bind rule.Grammar.action (fun code ->
            Re.exec_opt assignment (String.trim (Grammar.c_code code)))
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
          Option.bind (arg rest token) (fun (kind, evidence) ->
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
      when (not (List.mem child seen))
           && (not (keyword child))
           && child <> "expr"
           && scalar child = None ->
      rules build child
      |> List.concat_map (fun (r : Grammar.rule) ->
        expand (child :: seen) origins r r.rhs)
    | [ "RFC5838"; "bool" ] when rule.lhs = "ospf_proto_item" ->
      Build.check
        build
        rule
        ~action:
          {|OSPF_CFG->af_ext = $2; if (!ospf_cfg_is_v3()) cf_error("RFC5838 option requires OSPFv3");|};
      let check = Evidence.excerpt source rule.origin.path in
      let guard =
        [ check "static inline int ospf_cfg_is_v3(void) { return ! OSPF_CFG->ospf2; }"
        ; check "OSPF_CFG->ospf2 = $2;"
        ; check "this_proto->net_type = $2 ? NET_IP4 : 0;"
        ]
      in
      if proto.network = None
      then Option.to_list (field rule (guard @ origins) tokens)
      else []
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
      |> List.filter_map (fun (r : Grammar.rule) ->
        let bit = Families.network r.rhs in
        if Option.fold ~none:false ~some:(( <> ) bit) proto.network
        then None
        else
          Option.map
            (fun evidence ->
               let words, spellings = List.split (List.map (Build.keyword build) r.rhs) in
               form
                 ~origins:((checked build r :: spellings) @ origins @ evidence)
                 ~review:
                   "The protocol mask admits this family. BIRD checks the table and \
                    channel combination."
                 (String.concat "-" words)
                 [ "value", Block "channel" ]
                 [ Literal (String.concat " " words ^ " {\n")
                 ; Argument "value"
                 ; Literal "\n};"
                 ])
            (Lazy.force channel bit))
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
  let sequence = proto.sequence in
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
       let shorter (g : form) =
         f.name = g.name
         && g.args <> []
         && (f.args = [] || List.compare_lengths g.args f.args < 0)
       in
       if List.exists shorter forms
       then (
         let suffix =
           if f.args = [] then "default" else string_of_int (List.length f.args)
         in
         { f with name = f.name ^ "-" ^ suffix })
       else f)
    forms
;;
