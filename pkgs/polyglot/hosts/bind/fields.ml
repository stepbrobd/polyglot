open Polyglot
open Schema

let bare = Lexeme Matches.word
let boolean = Boolean { yes = "yes"; no = "no" }
let uint32 = Integer [ 0L, 4294967295L ]
let port = Integer [ 0L, 65535L ]

(* the printed grammar calls a port an integer. BIND checks some of them only when the
   daemon starts *)
let integer name =
  if name = "port" || String.ends_with ~suffix:"-port" name then port else uint32
;;

(* BIND reads these with strtoull and drops the overflow, so a negative or longer number
   would silently become another value *)
let magnitude = "[0-9]{1,19}[kKmMgG]?"
let percentage = "[0-9]{1,9}%"
let size = Lexeme ("[+]?" ^ magnitude)
let wildcard item = Or_token { item; tokens = [ "*" ] }

let text_keywords (row : Export.shape Export.row) (descriptor : Discovery.descriptor) =
  match descriptor.codec, Discovery.unavailable descriptor, row.body with
  | Other (_, syntax), None, [ Choices choices ] when syntax = row.syntax ->
    let keyword s = word s && not (String.contains s '.') in
    (match List.partition keyword choices with
     | (_ :: _ as words), [ "<quoted_string>" ] -> Some words
     | _ -> None)
  | _ -> None
;;

let text_id words = String.concat "." ("text" :: words)

let text_scopes rows =
  let collect (row, desc) =
    Option.map (fun words -> words, row.Export.origin) (text_keywords row desc)
  in
  let choices = List.filter_map collect rows in
  let scope words =
    let origins =
      List.filter_map
        (fun (keys, origin) -> if keys = words then Some origin else None)
        choices
    in
    let tag name kind = form ~origins name [ "value", kind ] [ Argument "value" ] in
    { id = text_id words
    ; forms = [ tag "text" Matches.quoted; tag "keyword" (Enum words) ]
    }
  in
  List.map fst choices |> List.sort_uniq compare |> List.map scope
;;

(* a printed alternation can supply keywords around one known scalar parser *)
let alternatives choices =
  let literal s = word s || s = "*" in
  let tokens, parsers = List.partition literal choices in
  let domain item = Some (if tokens = [] then item else Or_token { item; tokens }) in
  match parsers, tokens with
  | [ "<boolean>" ], _ -> domain boolean
  | [ "<integer>" ], _ -> domain uint32
  | [ "<size>" ], _ | [ "<sizeval>" ], _ -> domain size
  | [ "<percentage>" ], _ -> domain (Lexeme ("[+]?" ^ percentage))
  | [ "<sizeval>"; "<percentage>" ], _ ->
    domain (Lexeme (Printf.sprintf "[+]?(%s|%s)" magnitude percentage))
  | [ "<duration>" ], _ -> domain (Lexeme "[Pp0-9][a-zA-Z0-9.]*")
  | [ "<ipv4_address>" ], _ -> domain (Schema.address ~family:V4 ())
  | [ "<ipv6_address>" ], _ -> domain (Schema.address ~family:V6 ~zone:true ())
  | [], [ "yes"; "no"; "auto" ] -> Some (Or_token { item = boolean; tokens = [ "auto" ] })
  | [], _ :: _ when List.for_all word tokens -> Some (Enum tokens)
  | _ -> None
;;

type socket =
  { id : string
  ; query : bool
  ; none : bool
  ; address : Schema.kind
  }

(* the grammar printer omits the deprecated port accepted by these callbacks *)
let socket label syntax =
  let open Lexer in
  let choices query tokens =
    match Option.bind (Lexer.choices tokens) alternatives with
    | Some (Or_token { item = Ip _ as ip; tokens }) when List.mem "*" tokens ->
      let none = List.mem "none" tokens in
      let id = label ^ if query && not none then ".server" else "" in
      let address = Or_token { item = ip; tokens = List.filter (( <> ) "none") tokens } in
      Some { id; query; none; address }
    | _ -> None
  in
  match label with
  | "querysource4" | "querysource6" | "sockaddr4wild" | "v6addrportwild" ->
    (match Lexer.read label syntax with
     | [ { kind = Group ('[', [ { kind = Text "address"; _ } ]); _ }
       ; { kind = Group ('(', tokens); _ }
       ]
       when String.starts_with ~prefix:"query" label -> choices true tokens
     | [ { kind = Group ('(', tokens); _ } ]
       when not (String.starts_with ~prefix:"query" label) -> choices false tokens
     | _ -> None)
  | _ -> None
;;

let product label =
  "items."
  ^ String.map
      (function
        | ' ' -> '-'
        | c -> c)
      label
;;

let record name = "fields." ^ name

let list_item ~label (codec : Discovery.codec) =
  match codec with
  | String -> Some "strings"
  | Quoted -> Some "quoted"
  | Other ("portrange", "<portrange>") -> Some "ports"
  | Other ("netaddr", "( <ipv4_address> | <ipv6_address> )") -> Some "netaddr"
  | Other
      ( "sockaddrtls"
      , "( <ipv4_address> | <ipv6_address> ) [ port <integer> ] [ tls <string> ]" ) ->
    Some "forwarder"
  | Other
      ( "sockaddrnameport_element"
      , "( <quoted_string> [ port <integer> ] | <ipv4_address> [ port <integer> ] | \
         <ipv6_address> [ port <integer> ] )" ) -> Some "dual-stack"
  | Tuple
      [ ( "remoteselement"
        , Other
            ( "remotes_element"
            , "( <server-list> | <ipv4_address> [ port <integer> ] | <ipv6_address> [ \
               port <integer> ] )" ) )
      ; ("key", Keyword { optional = true; name = "key"; item = String })
      ; ("tls", Keyword { optional = true; name = "tls"; item = String })
      ] -> Some "remote"
  | Tuple _ | Keyed _ -> Some (product label)
  | _ -> None
;;

(* Each field consumes its own leading space, including optional keywords. *)
let optional name prefix item = [ name, Schema.optional ~prefix item ], [ Argument name ]
let keyword name item = optional name (" " ^ name ^ " ") item

let join parts =
  let args, emit = List.split parts in
  List.concat args, List.concat emit
;;

let field_name = function
  | "zone list" -> "zones"
  | "zone name" -> "name"
  | n -> n
;;

let rec field (name, (codec : Discovery.codec)) =
  let name = field_name name in
  let value ?(word = name) ?(prefix = " ") ?(omit = false) item =
    let slot ?(left = "") ?(right = "") kind =
      let before = prefix ^ left in
      if omit
      then
        Some
          ([ name, Schema.optional ~prefix:before ~suffix:right kind ], [ Argument name ])
      else
        Some
          ( [ name, kind ]
          , [ Literal before; Argument name ]
            @ if right = "" then [] else [ Literal right ] )
    in
    let list series = slot ~left:"{ " ~right:" }" series in
    match (item : Discovery.codec) with
    | Boolean -> slot boolean
    | String | Sensitive -> slot Matches.astring
    | Quoted -> slot Matches.quoted
    | Unquoted -> slot bare
    | Bracketed -> slot Braced
    | Other ("fixedpoint", "<fixedpoint>") ->
      slot (Lexeme "([0-9]{1,5}([.][0-9]{0,2})?|[.][0-9]{1,2})")
    | Other (("duration" | "duration_or_unlimited"), _) -> slot Word
    | Uint32 -> slot (integer word)
    | Enum choices -> slot (Enum choices)
    | Aml -> list Matches.list
    | Tuple _ -> slot (Variant (record name))
    | Other ("policy tuple", _) -> slot (Variant "policy")
    | List (label, elem) ->
      Option.bind (list_item ~label elem) (fun id -> list (Matches.series id))
    | Other (label, syntax) ->
      Option.bind (socket label syntax) (fun { id; _ } -> slot (Variant id))
    | _ -> None
  in
  match codec with
  | Keyword { optional; name = word; item } ->
    value ~word ~prefix:(" " ^ word ^ " ") ~omit:optional item
  | Keyed (head :: rest) ->
    let key (name, item) = name, Discovery.Keyword { optional = true; name; item } in
    tuple (head :: List.map key rest)
  | Other
      ( "controls_sockaddr"
      , "( <ipv4_address> | <ipv6_address> | * ) [ port ( <integer> | * ) ]" ) ->
    Some
      (join
         [ ( [ name, wildcard (Schema.address ~zone:true ()) ]
           , [ Literal " "; Argument name ] )
         ; keyword "port" (wildcard port)
         ])
  | Other ("void", "") -> Some ([], [])
  | Other ("dnstap_mode", "[ ( query | response ) ]") ->
    Some (optional name " " (Enum [ "query"; "response" ]))
  | Other ("optionalkeystorage", "[ key-directory | key-store <string> ]") ->
    Some (optional "storage" " " (Variant "storage"))
  | Other ("optionaltagrange", "[ tag-range <integer> <integer> ]") ->
    Some (optional "tags" " tag-range " (Variant "tags"))
  | Optional_bracketed -> Some (optional name " " Braced)
  | Other ("optional_uint32", "[ <integer> ]") -> Some (optional name " " uint32)
  | Other ("responsetype", "[ ( drop | fail ) ]") ->
    Some (optional name " " (Enum [ "drop"; "fail" ]))
  | _ -> value codec

and tuple fields =
  let rec derive acc = function
    | [] -> Some (join (List.rev acc))
    | item :: rest -> Option.bind (field item) (fun part -> derive (part :: acc) rest)
  in
  derive [] fields
;;

(* shared list elements retain every declaration that supplies the tuple *)
let products rows =
  let rec collect ?(field = false) (name, (codec : Discovery.codec)) =
    match codec with
    | List (label, item) ->
      let id = product label in
      let nested = collect (label, item) in
      if list_item ~label item = Some id then (id, item) :: nested else nested
    | Tuple fields | Keyed fields ->
      let nested = List.concat_map (collect ~field:true) fields in
      (* only tuples in field positions introduce an extra record *)
      (match codec with
       | Tuple _ when field -> (record (field_name name), codec) :: nested
       | _ -> nested)
    | Keyword { item; _ } -> collect ~field (name, item)
    | _ -> []
  in
  let row ((r : Export.shape Export.row), (d : Discovery.descriptor)) =
    if Option.is_some (Discovery.unavailable d)
    then []
    else List.map (fun key -> key, r.origin) (collect (r.name, d.codec))
  in
  let definitions = List.concat_map row rows in
  let define ((id, (item : Discovery.codec)) as key) =
    let origins =
      List.filter_map (fun (k, v) -> if k = key then Some v else None) definitions
      |> List.sort_uniq compare
    in
    let fields =
      match item with
      | Tuple fields -> fields
      | _ -> [ "value", item ]
    in
    match tuple fields with
    | None -> Source.fail "unrepresented BIND tuple %s" id
    | Some (args, pieces) ->
      let emit =
        match pieces with
        | Literal " " :: xs -> xs
        | Literal s :: xs when String.starts_with ~prefix:" " s ->
          Literal (String.sub s 1 (String.length s - 1)) :: xs
        | _ -> pieces
      in
      let tag =
        match item with
        | Keyed ((_, Keyword { name; _ }) :: _) -> name
        | _ -> "entry"
      in
      { id; forms = [ form ~origins tag args emit ] }
  in
  List.map fst definitions |> List.sort_uniq compare |> List.map define
;;

let scopes ~docs ~parser ~named =
  let parser = C_source.origin parser in
  let named = C_source.origin named in
  let endpoint = [ parser "parse_sockaddrsub"; parser "cfg_parse_rawport" ] in
  let choice enclosing origins name first rest =
    let docs = Option.map (fun d -> { d with relation = Enclosing }) (docs enclosing) in
    let field, kind = first in
    let args, emit = join rest in
    form ?docs ~origins name ((field, kind) :: args) (Argument field :: emit)
  in
  let netaddr = [ parser "parse_netaddr" ] in
  let remote = named "parse_remoteselement" :: endpoint in
  let dual = named "parse_sockaddrnameport" :: endpoint in
  let port = keyword "port" port in
  let tls = keyword "tls" Matches.astring in
  let key = keyword "key" Matches.astring in
  let address = "address", Schema.address ~zone:true () in
  let bounds origin kind keyword =
    form
      ~origins:[ origin ]
      "range"
      [ "lower", kind; "upper", kind ]
      [ Literal keyword; Argument "lower"; Literal " "; Argument "upper" ]
  in
  let storage = named "parse_keystore" in
  let interval = named "parse_portrange" in
  [ { id = "ports"
    ; forms =
        [ form
            ~origins:[ interval; named "parse_port" ]
            "port"
            [ "value", Integer [ 0L, 65535L ] ]
            [ Argument "value" ]
        ; bounds interval (Integer [ 0L, 65535L ]) "range "
        ]
    }
  ; { id = "tags"; forms = [ bounds (named "parse_optionaltagrange") uint32 "" ] }
  ; { id = "storage"
    ; forms =
        [ form ~origins:[ storage ] "directory" [] [ Literal "key-directory" ]
        ; form
            ~origins:[ storage ]
            "store"
            [ "value", Matches.astring ]
            [ Literal "key-store "; Argument "value" ]
        ]
    }
  ; { id = "netaddr"
    ; forms =
        [ choice
            "server-addresses"
            netaddr
            "address"
            ("value", Schema.address ~zone:true ())
            []
        ]
    }
  ; { id = "remote"
    ; forms =
        [ choice "primaries" remote "server" address [ port; key; tls ]
        ; choice "primaries" remote "group" ("name", Matches.astring) [ key; tls ]
        ]
    }
  ; { id = "forwarder"
    ; forms =
        [ choice
            "forwarders"
            (parser "cfg_parse_sockaddrtls" :: endpoint)
            "server"
            address
            [ port; tls ]
        ]
    }
  ; { id = "dual-stack"
    ; forms =
        [ choice "dual-stack-servers" dual "server" address [ port ]
        ; choice "dual-stack-servers" dual "host" ("name", Matches.astring) [ port ]
        ]
    }
  ]
;;
