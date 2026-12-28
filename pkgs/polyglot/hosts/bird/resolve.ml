open Polyglot
open Document
open Polyglot_extracted.Resolution

(* a saved schema must still spell each write as declared, including writes
   thought to leave the observed fields unchanged *)
let supported schema =
  let open Schema in
  let data = data schema in
  let find (scope : scope) name =
    List.find_opt (fun (f : form) -> f.name = name) scope.forms
  in
  let declarations (scope : scope) =
    let matches name (identity, args, emit) =
      match find scope name with
      | None -> false
      | Some f ->
        f.cardinality = Many
        && f.assigns = None
        && (f.identity, f.args, f.emit) = (identity, args, emit)
    in
    let header named kind =
      let name = (if named then "" else "anonymous-") ^ kind ^ "-bgp" in
      matches
        name
        (Headers.layout
           ~named
           ~from:(Some "from")
           ~id:"bgp"
           ~prefix:(kind ^ " bgp")
           ~scope:"bgp")
    in
    scope.id = "root"
    && Option.fold
         ~none:false
         ~some:(fun grammar ->
           let directive = Globals.compatible schema grammar "conf" in
           List.for_all
             (fun (f : form) ->
                match String.split_first ~sep:Globals.prefix f.name with
                | Some ("", name) -> directive { f with name }
                | _ -> true)
             scope.forms)
         data.grammar
    && List.for_all
         (fun kind -> header true kind && header false kind)
         [ "template"; "protocol" ]
    && List.for_all
         (fun decl -> matches (Declarations.id decl) (Declarations.layout decl))
         Declarations.[ Define; Function; Filter ]
    && matches
         "define"
         ( Some "name"
         , [ "name", Schema.identifier (); "value", Integer Scalars.uint32 ]
         , [ Literal "define "
           ; Argument "name"
           ; Literal " = "
           ; Argument "value"
           ; Literal ";"
           ] )
  in
  let slot kind field names = List.map (fun name -> name, (field, kind)) names in
  let writes =
    slot `Address "local_ip" [ "source-address"; "local-address" ]
    @ slot `Switch "disabled" [ "disabled" ]
    @ slot `Flag "multihop" [ "direct"; "multihop-default" ]
    @ slot `Number "local_port" [ "local-port" ]
    @ slot `Number "local_as" [ "local-as" ]
    @ slot `Number "hold_time" [ "hold-time" ]
    @ slot `Number "multihop" [ "multihop" ]
    @ slot `Number "connect_delay_time" [ "connect-delay-time"; "start-delay-time" ]
  in
  let input (form : form) =
    match form.args with
    | [] -> `Flag
    | [ ("value", Ip { family = Both; zone = false; prefix = None }) ] -> `Address
    | [ ("value", Boolean { yes = "on"; no = "off" }) ] -> `Switch
    | [ ("value", Integer_expr _) ] -> `Number
    | [ ("value", Quoted _) ] -> `Text
    | _ -> `Other
  in
  let spelling name kind =
    let words =
      match name with
      | "local-address" -> "local"
      | "multihop-default" -> "multihop"
      | "allow-local-as-default" -> "allow local as"
      | _ -> String.concat " " (String.split_on_char '-' name)
    in
    match kind with
    | `Flag -> [ Literal (words ^ ";") ]
    | _ -> [ Literal (words ^ " "); Argument "value"; Literal ";" ]
  in
  let neighbor (f : form) =
    let number prefix = function
      | Optional_arg { prefix = p; suffix = ""; item = Integer_expr _ } -> p = prefix
      | _ -> false
    in
    match f.args with
    | [ ("address", addr); ("port", port); ("as", asn); ("peer-type", mode) ] ->
      f.cardinality = Optional
      && f.identity = None
      && addr = optional ~prefix:" " (address ())
      && number " port " port
      && number " as " asn
      && mode = optional ~prefix:" " (Enum [ "internal"; "external" ])
      && f.assigns = None
      && f.emit
         = (Literal "neighbor" :: List.map (fun (k, _) -> Argument k) f.args)
           @ [ Literal ";" ]
    | _ -> false
  in
  let derived start =
    match data.grammar with
    | None -> Fun.const false
    | Some grammar -> Globals.compatible schema grammar start
  in
  let shared = derived Protocols.common
  and own = derived "bgp_proto.item" in
  let accepts (scope : scope) =
    let find = find scope in
    let matches (name, (dest, kind)) =
      match find name with
      | Some f -> f.assigns = Some dest && input f = kind && f.emit = spelling name kind
      | None -> false
    in
    let compatible (f : form) =
      match f.assigns with
      | Some ("remote_as" | "remote_ip" | "remote_port" | "peer_type") -> false
      | Some key when List.exists (fun (_, (dest, _)) -> key = dest) writes ->
        List.mem_assoc f.name writes
      | Some _ ->
        (match input f with
         | `Other -> shared f || own f
         | kind -> f.emit = spelling f.name kind)
      | None ->
        (match f.name, f.args with
         | "neighbor", _ -> true
         | "statements", [ ("value", Syntax _) ] -> f.emit = [ Argument "value" ]
         | "error-wait-time", [ ("lower", Integer_expr _); ("upper", Integer_expr _) ] ->
           f.emit
           = [ Literal "error wait time "
             ; Argument "lower"
             ; Literal ", "
             ; Argument "upper"
             ; Literal ";"
             ]
         | _, [ ("value", Block (("bgp.channel" | "bgp.flow") as id)) ] ->
           let _, emit = Families.bgp_body id in
           let header = String.concat " " (String.split_on_char '-' f.name) ^ " " in
           f.emit = join (Literal header :: emit)
         | _ -> false)
    in
    scope.id = "bgp"
    && List.for_all matches writes
    && Option.fold ~none:false ~some:neighbor (find "neighbor")
    && List.for_all compatible scope.forms
  in
  data.language = "bird"
  && data.root = "root"
  && Declarations.supports data.scopes
  && List.exists declarations data.scopes
  && List.exists accepts data.scopes
;;

type origin =
  | Initial of string
  | Postconfig of string
  | Written of
      { declaration : string
      ; index : int
      ; form : string
      ; argument : string
      }

type 'a field = ('a * origin) fact

type endpoint =
  { address : string field
  ; port : int64 field
  ; asn : int64 field
  }

type fields =
  { local : endpoint
  ; neighbor : endpoint
  ; peer_type : string field
  ; disabled : bool field
  ; hold_time : int64 field
  ; multihop : int64 field
  ; connect_delay : int64 field
  }

type peer =
  { explicit : fields
  ; parsed : fields
  ; anonymous : bool
  }

let empty =
  let endpoint = { address = Absent; port = Absent; asn = Absent } in
  { local = endpoint
  ; neighbor = endpoint
  ; peer_type = Absent
  ; disabled = Absent
  ; hold_time = Absent
  ; multihop = Absent
  ; connect_delay = Absent
  }
;;

let initial name =
  let set v = Known (v, Initial name) in
  let endpoint = { empty.local with port = set 179L } in
  { empty with
    local = endpoint
  ; neighbor = endpoint
  ; disabled = set false
  ; hold_time = set 240L
  ; connect_delay = set 5L
  }
;;

let lookup at table key =
  match Hashtbl.find_opt table key with
  | Some x -> x
  | None -> Source.fail "%s cannot resolve %s" at key
;;

let write constants name state (index, item) =
  let { form; args; at } = item in
  let origin argument =
    Written { declaration = name; index; form = "bgp." ^ form.name; argument }
  in
  let apply field changes =
    match analyze field changes with
    | None -> Source.fail "%s repeats an inherited neighbor address" at
    | Some result -> result
  in
  let set field key v = apply field [ Write (v, origin key) ] in
  let argument key =
    match List.assoc_opt key args with
    | Some v -> v
    | None -> Source.fail "%s is missing %s" at key
  in
  let invalid key = Source.fail "unexpected BGP resolution slot %s.%s" at key in
  let number key field =
    match argument key with
    | Omitted -> field
    | Integer n -> set field key n
    | Identifier name -> set field key (lookup at constants name)
    | _ -> invalid key
  in
  let address ~neighbor key field =
    match argument key with
    | Omitted -> field
    | Token ip ->
      let value = ip, origin key in
      let action = if neighbor then RequireEmpty value else Write value in
      apply field (if References.nonzero ip then [ action ] else [ action; Reset ])
    | _ -> invalid key
  in
  let scalar = number "value" in
  let { local; neighbor; _ } = state in
  match form.name, form.assigns with
  | "statements", None ->
    (* A grammar tree can write any field. Later typed writes refine it again. *)
    let unknown field = apply field [ Opaque ] in
    let endpoint e =
      { address = unknown e.address; asn = unknown e.asn; port = unknown e.port }
    in
    { local = endpoint local
    ; neighbor = endpoint neighbor
    ; peer_type = unknown state.peer_type
    ; disabled = unknown state.disabled
    ; hold_time = unknown state.hold_time
    ; multihop = unknown state.multihop
    ; connect_delay = unknown state.connect_delay
    }
  | "neighbor", None ->
    let peer_type =
      match argument "peer-type" with
      | Omitted -> state.peer_type
      | Token kind -> set state.peer_type "peer-type" kind
      | _ -> invalid "peer-type"
    in
    { state with
      peer_type
    ; neighbor =
        { address = address ~neighbor:true "address" neighbor.address
        ; port = number "port" neighbor.port
        ; asn = number "as" neighbor.asn
        }
    }
  | _, Some "disabled" ->
    (match argument "value" with
     | Boolean { value; _ } -> { state with disabled = set state.disabled "value" value }
     | _ -> invalid "value")
  | _, Some "local_ip" ->
    { state with
      local = { local with address = address ~neighbor:false "value" local.address }
    }
  | _, Some "local_as" -> { state with local = { local with asn = scalar local.asn } }
  | _, Some "local_port" -> { state with local = { local with port = scalar local.port } }
  | _, Some "hold_time" -> { state with hold_time = scalar state.hold_time }
  | _, Some "connect_delay_time" ->
    { state with connect_delay = scalar state.connect_delay }
  | _, Some "multihop" ->
    let multihop =
      match form.name with
      | "direct" -> set state.multihop "direct" 0L
      | "multihop-default" -> set state.multihop "multihop" 64L
      | _ -> scalar state.multihop
    in
    { state with multihop }
  | _, Some ("remote_as" | "remote_ip" | "remote_port" | "peer_type") ->
    Source.fail "unsupported peer assignment at %s" at
  | _, Some _ | "error-wait-time", None -> state
  | _, None ->
    (match form.args with
     | [ ("value", Schema.Block _) ] -> state
     | _ -> Source.fail "unsupported BGP effect at %s" at)
;;

(* BIRD finalizes a protocol before subsequent declarations can copy it.
   A template retains the unset multihop sentinel. *)
let finish name local state =
  let internal =
    match state.peer_type with
    | Known ("internal", _) -> true
    | _ -> false
  in
  let remote =
    match state.neighbor.asn with
    | Known (n, _) -> n
    | _ -> 0L
  in
  let assigned n = Known (n, Postconfig name) in
  let neighbor =
    if remote = 0L && internal
    then { state.neighbor with asn = assigned local }
    else state.neighbor
  in
  let same_as = (internal && remote = 0L) || local = remote in
  (match state.peer_type with
   | Absent when remote = 0L ->
     Source.fail "protocol %s requires a remote AS or peer type" name
   | Known ("external", _) when same_as ->
     Source.fail "protocol %s has equal external ASNs" name
   | Known ("internal", _) when not same_as ->
     Source.fail "protocol %s has different internal ASNs" name
   | _ -> ());
  let multihop =
    match state.multihop with
    | Absent -> assigned (if same_as then 64L else 0L)
    | v -> v
  in
  { state with neighbor; multihop }
;;

let postconfig name state =
  if state.neighbor.address = Absent
  then Source.fail "protocol %s requires a neighbor address" name;
  match state.local.asn, state.neighbor.asn, state.peer_type with
  | Absent, _, _ -> Source.fail "protocol %s requires local AS" name
  | Known (0L, _), _, _ -> Source.fail "protocol %s requires a nonzero local AS" name
  | Unknown, _, _ | _, Unknown, _ | _, _, Unknown ->
    (* implicit remote AS and multihop depend on the AS relationship *)
    let asn =
      match state.neighbor.asn with
      | Known (n, _) as value when n <> 0L -> value
      | _ -> Unknown
    in
    let multihop = if state.multihop = Absent then Unknown else state.multihop in
    { state with neighbor = { state.neighbor with asn }; multihop }
  | Known (local, _), _, _ -> finish name local state
;;

let origin = function
  | Initial name -> `Assoc [ "declaration", `String name; "phase", `String "initial" ]
  | Postconfig name ->
    `Assoc [ "declaration", `String name; "phase", `String "postconfig" ]
  | Written { declaration; index; form; argument } ->
    `Assoc
      [ "declaration", `String declaration
      ; "index", `Int index
      ; "form", `String form
      ; "argument", `String argument
      ]
;;

let canonical = function
  | Known (value, site) ->
    let ip = Unix.string_of_inet_addr (Unix.inet_addr_of_string value) in
    let ip =
      if String.starts_with ~prefix:"::ffff:" ip && String.contains ip '.'
      then String.sub ip 7 (String.length ip - 7)
      else ip
    in
    Known (ip, site)
  | other -> other
;;

let fields ~parsed state =
  let fact encode = function
    | Absent -> `Assoc [ "state", `String "absent" ]
    | Known (v, site) ->
      `Assoc [ "state", `String "known"; "value", encode v; "origin", origin site ]
    | Unknown ->
      `Assoc [ "state", `String "unknown"; "reason", `String "unmodeled BGP write" ]
  in
  let text = fact (fun s -> `String s) in
  let number = fact (fun n -> `Int (Int64.to_int n)) in
  let endpoint e =
    [ "address", text (if parsed then canonical e.address else e.address)
    ; "port", number e.port
    ; "as", number e.asn
    ]
  in
  [ "local", `Assoc (endpoint state.local)
  ; "neighbor", `Assoc (("peer-type", text state.peer_type) :: endpoint state.neighbor)
  ; "hold-time", number state.hold_time
  ; "connect-delay-time", number state.connect_delay
  ; "disabled", fact (fun v -> `Bool v) state.disabled
  ; "multihop", number state.multihop
  ]
;;

let resolve declarations =
  let constants = Hashtbl.create 16
  and peers = Hashtbl.create 16 in
  let group = ref []
  and gaps = ref [] in
  let declaration (name, item) =
    let arg key = List.assoc_opt key item.args in
    match item.form.name, name with
    | "define", Some name ->
      (match arg "value" with
       | Some (Integer n) -> Hashtbl.add constants name n
       | _ -> Source.fail "expected an integer at %s" item.at);
      None
    | ( ( "template-bgp"
        | "protocol-bgp"
        | "anonymous-template-bgp"
        | "anonymous-protocol-bgp" )
      , Some name ) ->
      let template = String.ends_with ~suffix:"template-bgp" item.form.name in
      let anonymous = Option.is_none item.form.identity in
      let parent =
        match arg "from" with
        | Some (Identifier parent) -> lookup item.at peers parent
        | Some Omitted -> { explicit = empty; parsed = initial name; anonymous }
        | _ -> Source.fail "invalid BGP parent at %s" item.at
      in
      let body =
        match arg "body" with
        | Some (Block block) -> List.mapi (fun n v -> n, v) block.items
        | _ -> Source.fail "invalid BGP body at %s" item.at
      in
      let apply previous = List.fold_left (write constants name) previous body in
      let explicit = apply parent.explicit
      and parsed = apply parent.parsed in
      let parsed = if template then parsed else postconfig name parsed in
      Hashtbl.add peers name { explicit; parsed; anonymous };
      group := (template, name) :: !group;
      if template then None else Some (Some name)
    | ( ( "router-id"
        | "function"
        | "filter"
        | "syntax-define"
        | "syntax-function"
        | "syntax-filter"
        | "anonymous-template-device"
        | "anonymous-protocol-device" )
      , _ ) -> None
    | kind, _ when String.starts_with ~prefix:"table-" kind -> None
    | kind, _ when String.starts_with ~prefix:Globals.prefix kind -> None
    | kind, Some _
      when (String.starts_with ~prefix:"protocol-" kind
            || String.starts_with ~prefix:"template-" kind)
           &&
           match arg "body" with
           | Some (Block block) -> block.scope.id <> "bgp"
           | _ -> false -> None
    | kind, _ ->
      gaps := ("root." ^ kind) :: !gaps;
      Some None
  in
  let entries = List.filter_map declaration declarations in
  match members entries with
  | Known names ->
    let render name =
      let peer = Hashtbl.find peers name in
      ( name
      , `Assoc
          ([ "anonymous", `Bool peer.anonymous
           ; "parsed", `Assoc (fields ~parsed:true peer.parsed)
           ]
           @ fields ~parsed:false peer.explicit) )
    in
    let protocols template =
      `Assoc
        [ ( "bgp"
          , `Assoc
              (List.filter_map
                 (fun (t, n) -> if template = t then Some (render n) else None)
                 !group) )
        ]
    in
    `Assoc
      [ ( "membership"
        , `Assoc
            [ "state", `String "known"
            ; "value", `List (List.map (fun n -> `String n) names)
            ] )
      ; "protocol", protocols false
      ; "template", protocols true
      ]
  | Unknown ->
    `Assoc
      [ ( "membership"
        , `Assoc
            [ "state", `String "unknown"
            ; "reason", `String "unmodeled root effects"
            ; "forms", `List (List.rev_map (fun s -> `String s) !gaps)
            ] )
      ]
  | Absent -> Source.fail "missing membership result"
;;

let run doc =
  if not (supported doc.schema)
  then Error "unsupported BIRD peer query schema"
  else
    Result.bind (References.declarations doc) (fun declarations ->
      Source.protect (fun () -> resolve declarations))
;;
