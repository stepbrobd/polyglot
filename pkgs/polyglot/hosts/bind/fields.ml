open Polyglot
open Schema

let boolean = Boolean { yes = "yes"; no = "no" }
let uint32 = Integer [ 0L, 4294967295L ]
let port = Integer [ 0L, 65535L ]
let wildcard item = Or_token { item; tokens = [ "*" ] }

let text_keywords (row : Export.shape Export.row) (descriptor : Discovery.descriptor) =
  match descriptor.codec, descriptor.flags, row.body with
  | Other (_, syntax), [], [ Choices choices ] when syntax = row.syntax ->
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

(* A printed alternation can supply keywords around one known scalar parser. *)
let alternatives choices =
  let literal s = word s || s = "*" in
  let tokens, parsers = List.partition literal choices in
  let domain item = Some (if tokens = [] then item else Or_token { item; tokens }) in
  match parsers, tokens with
  | [ "<boolean>" ], _ -> domain boolean
  | [ "<integer>" ], _ -> domain uint32
  | [ "<ipv4_address>" ], _ -> domain Ipv4
  | [ "<ipv6_address>" ], _ -> domain Ipv6
  | [], [ "yes"; "no"; "auto" ] -> Some (Or_token { item = boolean; tokens = [ "auto" ] })
  | [], _ :: _ when List.for_all word tokens -> Some (Enum tokens)
  | _ -> None
;;

let list_item (codec : Discovery.codec) =
  match codec with
  | String | Quoted -> Some "strings"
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
      ; ("key", Other ("optional_keyref", "[ key <string> ]"))
      ; ("tls", Other ("tlsoptional", "[ tls <string> ]"))
      ] -> Some "remote"
  | _ -> None
;;

(* Each field consumes its own leading space, including optional keywords. *)
let required name item = [ name, item ], [ Literal " "; Argument name ]
let optional name prefix item = [ name, Optional_arg { prefix; item } ], [ Argument name ]
let keyword name item = optional name (" " ^ name ^ " ") item
let group name item = [ name, item ], [ Literal " { "; Argument name; Literal " }" ]

let join parts =
  let args, emit = List.split parts in
  List.concat args, List.concat emit
;;

let field (name, (codec : Discovery.codec)) =
  let scalar item = Some (required name item) in
  let opt item = Some (keyword name item) in
  match codec with
  | Boolean -> scalar boolean
  | String | Quoted -> scalar Matches.quoted
  | Uint32 -> scalar uint32
  | Enum choices -> scalar (Enum choices)
  | Aml -> Some (group name Matches.list)
  | List item -> Option.map (fun id -> group name (Matches.series id)) (list_item item)
  | Other ("optional_uint32", "[ <integer> ]") -> Some (optional name " " uint32)
  | Other ("responsetype", "[ ( drop | fail ) ]") ->
    Some (optional name " " (Enum [ "drop"; "fail" ]))
  | Other ("optional_sourceaddr4", "[ source ( <ipv4_address> | * ) ]")
    when name = "source" -> opt (wildcard Ipv4)
  | Other ("optional_sourceaddr6", "[ source-v6 ( <ipv6_address> | * ) ]")
    when name = "source-v6" -> opt (wildcard Ipv6)
  | Other ("transport-acl tuple", "[ port <integer> ] [ transport <string> ]") ->
    Some (join [ keyword "port" uint32; keyword "transport" Matches.quoted ])
  | Other
      ( "listenon tuple"
      , "[ port <integer> ] [ proxy <string> ] [ tls <string> ] [ http <string> ]" ) ->
    Some
      (join
         (keyword "port" uint32
          :: List.map (fun k -> keyword k Matches.quoted) [ "proxy"; "tls"; "http" ]))
  | Other (_, syntax) when syntax = "[ " ^ name ^ " <integer> ]" -> opt uint32
  | Other (_, syntax) when syntax = "[ " ^ name ^ " <boolean> ]" -> opt boolean
  | Other (_, syntax) when syntax = "[ " ^ name ^ " <string> ]" -> opt Matches.quoted
  | Other (_, syntax) when syntax = name ^ " <integer>" ->
    Some ([ name, uint32 ], [ Literal (" " ^ name ^ " "); Argument name ])
  | _ -> None
;;

let tuple fields =
  let rec derive acc = function
    | [] -> Some (join (List.rev acc))
    | item :: rest -> Option.bind (field item) (fun part -> derive (part :: acc) rest)
  in
  derive [] fields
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
  let tls = keyword "tls" Matches.quoted in
  let key = keyword "key" Matches.quoted in
  let address = "address", Ip in
  [ { id = "netaddr"
    ; forms = [ choice "server-addresses" netaddr "address" ("value", Ip) [] ]
    }
  ; { id = "remote"
    ; forms =
        [ choice "primaries" remote "server" address [ port; key; tls ]
        ; choice "primaries" remote "group" ("name", Matches.quoted) [ key; tls ]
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
        ; choice "dual-stack-servers" dual "host" ("name", Matches.quoted) [ port ]
        ]
    }
  ]
;;
