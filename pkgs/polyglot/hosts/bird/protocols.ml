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
  let action = Build.code start in
  let assign = Re.Perl.compile_pat {|(?:^|;)this_proto->net_type=([^;]+);|} in
  let fail () = Source.fail "unknown initial network in %s" (Grammar.describe start) in
  let network = function
    | "0" -> None
    | name when Re.execp (Re.Perl.compile_pat {|^NET_[A-Z0-9_]+$|}) name -> Some name
    | _ -> fail ()
  in
  match Re.all assign action with
  | [] when not (String.includes ~affix:"net_type" action) -> None
  | [ m ] ->
    let value = Re.Group.get m 1 in
    (match String.split_first ~sep:"?" value with
     | None -> network value
     | Some ("$2", choices) ->
       (match String.split_first ~sep:":" choices, Option.map Build.compact variant with
        | Some (yes, _), Some "$$=1;" -> network yes
        | Some (_, no), Some "$$=0;" -> network no
        | _ -> fail ())
     | _ -> fail ())
  | _ -> fail ()
;;

let headers source build =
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
      ; origins =
          Registration.allocation source (List.hd words) start @ origins @ spellings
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
        let review = Limits.description (rule.lhs, name) in
        Some
          (form
             ?assigns
             ?review
             ~origins:(sources @ evidence.word)
             name
             (List.rev args)
             emit)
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
    | [ "IGP"; "TABLE"; "rtable" ] when rule.lhs = "static_proto" ->
      Build.check
        build
        rule
        ~action:
          {|if ($4->addr_type == NET_IP4)
      STATIC_CFG->igp_table_ip4 = $4;
    else if ($4->addr_type == NET_IP6)
      STATIC_CFG->igp_table_ip6 = $4;
    else
      cf_error("Incompatible IGP table type");|};
      let targets = [ "root.table-ipv4"; "root.table-ipv6" ] in
      let restrict (f : form) =
        { f with
          args = [ "value", Symbol { max_length = evidence.max_length; targets } ]
        ; cardinality = Many
        ; review =
            Some
              "Select the IPv4 and IPv6 IGP tables by name. The last declaration per \
               family applies."
        }
      in
      Option.to_list (Option.map restrict (field rule origins tokens))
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
    | [ start; "channel_opt_list"; "channel_end" ] ->
      let origins =
        [ Build.rule build "channel_opt_list" "'{' channel_opts '}'"
        ; Build.rule build "channel_opts" ""
        ; Build.rule build "channel_opts" "channel_opts channel_item ';'"
        ; Build.rule build "channel_end" ""
        ]
        @ origins
        @ evidence.word
      in
      rules build start
      |> List.concat_map (Families.common build)
      |> List.filter_map (fun (bit, tokens, at) ->
        if Option.fold ~none:false ~some:(( <> ) bit) proto.network
        then None
        else
          Option.map
            (fun evidence ->
               let words, spellings =
                 List.split (List.map (Build.keyword build) tokens)
               in
               form
                 ~origins:(at @ spellings @ origins @ evidence)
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
