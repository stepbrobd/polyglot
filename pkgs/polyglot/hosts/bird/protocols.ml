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
        Some (start, sequence, inner_name, Build.checked build r :: origins)
      in
      match proto.rhs, r.rhs with
      | [ _; "'}'" ], [ start; "proto_name"; "'{'" ] -> found start block false []
      | [ _; "'}'" ], [ start; "'{'" ] -> found start block true []
      | [ _ ], [ start; "proto_name"; "'{'"; sequence; "'}'" ] ->
        found start sequence false [ Build.rule build sequence "" ]
      | _ -> None
    in
    let start, sequence, inner_name, origins =
      Build.branches build block
      |> List.filter_map opening
      |> Build.unique (block ^ " opening")
    in
    let start = Build.branches build start |> Build.unique start in
    let origins = Build.checked build start :: Build.checked build proto :: origins in
    let variant action origins tokens =
      if tokens = [] then Source.fail "empty BIRD protocol variant in %s" start.lhs;
      let words, spellings = List.split (List.map (Build.keyword build) tokens) in
      { words
      ; id = String.concat "" words
      ; sequence
      ; network = initial_network start action
      ; origins =
          origins @ Registration.allocation source (List.hd words) start @ spellings
      }
    in
    match start.rhs, inner_name with
    | [ "proto_start"; token ], false | [ "proto_start"; token; "$@"; "proto_name" ], true
      ->
      (match Build.branches build token with
       | [] -> [ variant None origins [ token ] ]
       | choices ->
         List.map
           (fun (r : Grammar.rule) ->
              variant r.action (Build.checked build r :: origins) r.rhs)
           choices)
    | _ -> Source.fail "unknown BIRD protocol header %s" (Grammar.describe start)
  in
  List.concat_map header (Build.branches build "proto")
;;

(* two rules for one destination can differ only in an operand that one leaves out *)
let merge forms =
  let bare (f : form) (g : form) =
    match f.emit, g.args, g.emit with
    | [ Literal text ], [ (arg, kind) ], [ Literal head; Argument _; Literal last ]
      when f.name = g.name
           && Option.is_some f.assigns
           && f.assigns = g.assigns
           && text = String.trim head ^ last ->
      Some
        (form
           ?assigns:g.assigns
           ?docs:g.docs
           ?review:g.review
           ~origins:(g.origins @ f.origins)
           g.name
           [ arg, optional ~prefix:" " kind ]
           [ Literal (String.trim head); Argument arg; Literal last ])
    | _ -> None
  in
  List.filter_map
    (fun f ->
       if List.exists (fun g -> Option.is_some (bare f g)) forms
       then None
       else Some (Option.value ~default:f (List.find_map (fun g -> bare g f) forms)))
    forms
;;

(* a longer spelling can share its keywords with a shorter one *)
let distinct forms =
  let rename (f : form) =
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
    else f
  in
  List.map rename forms
;;

let common = "proto_item"

(* a setting without a codec for its operand keeps the grammar tree *)
let setting
      source
      build
      evidence
      ~read
      ~manual
      ?labels
      (rule : Grammar.rule)
      origins
      tokens
  =
  let tree = lazy (Option.is_some (Limits.setting build rule)) in
  let operand name =
    match read name with
    | None when Build.branches build name <> [] && Lazy.force tree ->
      Some (fun _ _ -> Globals.choices build name)
    | codec -> codec
  in
  let document (f : form) =
    let words = String.split_on_char '-' f.name in
    let docs =
      match rule.lhs with
      | lhs when lhs = common -> Manual.shared manual words
      | "bgp_proto" -> Some (Manual.bgp manual words)
      | "channel_item" | "channel_item_" ->
        Manual.option manual rule.lhs (String.concat " " words)
      | _ -> None
    in
    { f with docs }
  in
  (* a rule that only prepares state has no spelling *)
  let silent, actions =
    List.filter_map
      (fun name ->
         match Build.branches build name with
         | [ ({ rhs = []; _ } as r) ] -> Some (name, Build.checked build r)
         | _ -> None)
      tokens
    |> List.split
  in
  Scalars.field build evidence operand ?labels ~silent rule (origins @ actions) tokens
  |> Option.map document
;;

let body source build (evidence : Evidence.t) ~read ~manual ~channels (proto : t) =
  let channel = lazy (channels (List.hd proto.words)) in
  let keyword = Build.is_keyword build in
  let field = setting source build evidence ~read ~manual in
  let rec expand seen parents (rule : Grammar.rule) tokens =
    let origins = Build.checked build rule :: parents in
    match tokens with
    | [ child ]
      when (not (List.mem child seen))
           && (not (keyword child))
           && Option.is_none (read child) ->
      Build.branches build child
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
      field rule origins tokens |> Option.to_list |> List.concat_map Families.igp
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
    | [ "ERROR"; "WAIT"; "TIME"; "expr"; "','"; "expr" ] ->
      let ordered =
        String.starts_with ~prefix:"BGP_CFG->error_delay_time_min=$5;" (Build.code rule)
      in
      let labels = if ordered then [ "lower"; "upper" ] else [] in
      field ~labels rule origins tokens |> Option.to_list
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
      Build.branches build start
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
      Build.branches build start
      |> List.filter_map (fun (r : Grammar.rule) ->
        match r.rhs with
        | [ token; "idval" ] when keyword token ->
          let name, at = Build.keyword build token in
          let origins =
            [ Build.checked build r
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
  List.concat_map statement (Build.branches build sequence) |> merge |> distinct
;;
