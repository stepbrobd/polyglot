open Polyglot
open Schema

let check_version version =
  match String.split_on_char '.' version with
  | [ "9"; "20"; patch ] when String.for_all Char.Ascii.is_digit patch -> ()
  | _ -> Source.fail "configure.ac: expected a BIND 9.20 release, got %s" version
;;

let select
      ~docs
      ~network
      scope
      ((row : Export.shape Export.row), (descriptor : Discovery.descriptor))
  =
  let id = Export.id scope in
  let name = row.name in
  let stale expected =
    Source.fail
      "%s:%d: expected %s.%s %s, got %s"
      row.origin.path
      row.origin.line
      id
      name
      expected
      row.text
  in
  let exclude reason =
    Either.Right { scope = id; name; origin = row.origin; reason; count = 1 }
  in
  let cardinality = if List.mem "multi" descriptor.flags then Many else Optional in
  let exported = List.filter (( <> ) "not configured") row.flags in
  let make ?(space = " ") ?review ?identity ?(extra = []) args pieces =
    let notes =
      match id, name with
      | "named.controls", "unix" ->
        [ "The 9.20 parser accepts Unix controls but the configuration checker rejects \
           them."
        ]
      | "options", "directory" ->
        [ "This changes the base directory for later relative paths." ]
      | _ -> []
    in
    let flags =
      List.filter
        (fun flag -> not (List.mem flag [ "multi"; "callback" ]))
        descriptor.flags
    in
    let flags =
      if flags = []
      then []
      else [ "BIND flags this declaration as " ^ String.concat ", " flags ^ "." ]
    in
    let fields =
      List.filter_map
        (fun (field, flag) ->
           if flag = "experimental"
           then Some (Printf.sprintf "BIND flags %s as experimental." field)
           else None)
        descriptor.fields
    in
    let review =
      match Option.to_list review @ notes @ flags @ fields with
      | [] -> None
      | items -> Some (String.concat " " items)
    in
    let expected = Discovery.exported_flags (id ^ "." ^ name) descriptor.flags in
    if List.sort String.compare exported <> expected
    then stale "with matching export flags";
    Either.Left
      (form
         ?review
         ?identity
         ~cardinality
         ?docs:(Manual.lookup docs id name)
         ~origins:(row.origin :: extra)
         name
         args
         ((Literal (name ^ space) :: pieces) @ [ Literal ";" ]))
  in
  let scalar ?review ?extra kind =
    make ?review ?extra [ "value", kind ] [ Argument "value" ]
  in
  let clauses kind args =
    args @ [ "body", Block kind ], [ Literal "{\n"; Argument "body"; Literal "\n}" ]
  in
  let named kind =
    let args, body = clauses kind [ "name", Matches.astring ] in
    let identity, review =
      match id, name with
      | _, "dlz" -> None, Some "BIND searches these databases in declaration order."
      | "named.logging", "channel" ->
        None, Some "A channel name may occur more than once."
      | _ -> Some "name", None
    in
    make ?identity ?review args ([ Argument "name"; Literal " " ] @ body)
  in
  let alternatives tokens =
    match Fields.alternatives tokens with
    | Some kind -> scalar kind
    | None -> exclude "unsupported alternative"
  in
  let collection entries =
    make [ "value", entries ] [ Literal "{ "; Argument "value"; Literal " }" ]
  in
  let open Discovery in
  match scope, name, descriptor.codec, descriptor.flags, row.body with
  | Named, "acl", Tuple [ ("name", String); ("value", Aml) ], [ "multi" ], _ ->
    make
      ~identity:"name"
      [ "name", Matches.astring; "value", Matches.list ]
      [ Argument "name"; Literal " { "; Argument "value"; Literal " }" ]
  | Named, "options", Map, [], _ ->
    make [ "value", Block "options" ] [ Literal "{\n"; Argument "value"; Literal "\n}" ]
  | ( Named
    , "view"
    , Tuple
        [ ("name", String)
        ; ("class", Other ("optional_class", "[ <class> ]"))
        ; ("options", Map)
        ]
    , [ "multi" ]
    , _ ) ->
    let args, body =
      clauses
        "view"
        [ "name", Matches.astring; "class", Schema.optional ~prefix:" " Word ]
    in
    make
      ~review:"BIND uses the first matching view. Keep the list in selection order."
      args
      ([ Argument "name"; Argument "class"; Literal " " ] @ body)
  | Named, ("acl" | "options" | "view"), _, _, _ -> stale "with its configured header"
  | Zone "in-view", "in-view", String, [], _ -> exclude "scope discriminator"
  | Zone kind, "type", Enum values, [], [ Atom atom ]
    when atom = kind && List.mem kind values -> exclude "scope discriminator"
  | Zone _, "type", _, _, _ -> stale "with a zone discriminator"
  | ( (Options | View)
    , "check-names"
    , Tuple [ ("type", Enum types); ("mode", Enum modes) ]
    , [ "multi" ]
    , [ Choices classes; Choices policies ] )
    when types = classes
         && modes = policies
         && List.mem "response" classes
         && List.mem "warn" policies ->
    make
      ~review:
        "The first choice is the class and the second is the policy. BIND checks class \
         combinations."
      [ "class", Enum classes; "policy", Enum policies ]
      [ Argument "class"; Literal " "; Argument "policy" ]
  | (Options | View), "check-names", _, _, _ ->
    stale "with repeated class and policy choice groups in that order"
  | (Options | View), "disable-empty-zone", String, [ "multi" ], [ Atom "<string>" ] ->
    (* check_name rejects an unfinished escape at the end of a DNS name *)
    scalar ~review:"BIND checks the DNS name in check_options." Matches.quoted
  | _, _, codec, _, body ->
    (match Discovery.unavailable descriptor with
     | Some why -> exclude why
     | None ->
       (match codec, body with
        | Aml, [ Address_match_list ] -> collection Matches.list
        | (String | Sensitive), [ Atom "<string>" ] -> scalar Matches.astring
        | Quoted, [ Atom "<quoted_string>" ] -> scalar Matches.quoted
        | List (label, item), [ Complex ] ->
          (match Fields.list_item ~label item with
           | Some name -> collection (Matches.series name)
           | None -> exclude "unsupported list element")
        | Map, [ Complex ] ->
          make
            [ "value", Block (id ^ "." ^ name) ]
            [ Literal "{\n"; Argument "value"; Literal "\n}" ]
        | Tuple [ ("name", String); ("options", Map) ], [ Atom "<string>"; Complex ]
        | Named_map, [ Atom "<string>"; Complex ] -> named (id ^ "." ^ name)
        | Prefix_map, [ Atom "<netprefix>"; Complex ] ->
          let prefix, extra = network name in
          let args, body = clauses (id ^ "." ^ name) [ "prefix", prefix ] in
          make ~extra args ([ Argument "prefix"; Literal " " ] @ body)
        | Uint32, [ Atom "<integer>" ] -> scalar (Fields.integer name)
        | Boolean, [ Atom "<boolean>" ] ->
          scalar
            ~review:"Use yes and no as canonical Boolean spellings."
            (Boolean { yes = "yes"; no = "no" })
        | Enum values, [ Choices choices ]
          when List.sort compare values = List.sort compare choices ->
          scalar (Enum values)
        | Keyed _, _ ->
          (match Fields.field ("value", codec) with
           | Some (args, pieces) -> make ~space:"" args pieces
           | None -> exclude "unsupported keyed tuple")
        | Tuple fields, _ ->
          let identity, prefix, fields =
            match fields with
            | ("name", String) :: rest
              when scope = Named
                   && List.mem
                        name
                        [ "remote-servers"; "masters"; "primaries"; "parental-agents" ] ->
              ( Some "name"
              , [ [ "name", Matches.astring ], [ Literal " "; Argument "name" ] ]
              , rest )
            | _ -> None, [], fields
          in
          (match Fields.tuple fields with
           | Some part ->
             let args, emit = Fields.join (prefix @ [ part ]) in
             make ~space:"" ?identity args emit
           | None -> exclude "unsupported tuple field")
        | Unquoted, [ Atom "<string>" ] -> scalar Fields.bare
        | Bracketed, [ Complex ] -> scalar Braced
        | Other ("server_key", "<server_key>"), _ -> scalar Matches.astring
        | Other ("void", ""), [] -> make ~space:"" [] []
        | Other ("duration", "<duration>"), _ ->
          scalar ~review:"BIND checks the duration or TTL literal." Word
        | Other ("netaddr6", "<ipv6_address>"), _ ->
          scalar (Schema.address ~family:V6 ~zone:true ())
        | Other ("update_policy", _), _ -> scalar (Variant "update")
        | Other (("dnstapoutput" | "log_file"), syntax), _ ->
          let args, emit = Callbacks.file syntax in
          make ~space:"" args emit
        | Other ("optional_facility", "[ <syslog_facility> ]"), _ ->
          make
            ~space:""
            [ "facility", Schema.optional ~prefix:" " Matches.astring ]
            [ Argument "facility" ]
        | Other ("log_severity", "<log_severity>"), _ ->
          make
            ~review:"Only debug accepts an optional numeric level."
            [ "mode", Word; "level", Schema.optional ~prefix:" " Fields.uint32 ]
            [ Argument "mode"; Argument "level" ]
        | Other (label, syntax), _ ->
          (match Fields.socket label syntax, body with
           | Some socket, _ -> scalar (Variant socket.id)
           | None, [ Choices tokens ] ->
             (match Fields.text_keywords row descriptor with
              | Some words -> scalar (Variant (Fields.text_id words))
              | None -> alternatives tokens)
           | None, _ -> exclude "unsupported descriptor")
        | ( ( String
            | Quoted
            | Keyword _
            | Sensitive
            | Bracketed
            | Optional_bracketed
            | Unquoted )
          , _ ) -> exclude "unsupported descriptor"
        | _ -> stale "to match its configured scalar descriptor"))
;;

let project ~docs ~network scope rows =
  let id = Export.id scope in
  let forms, excluded = List.partition_map (select ~docs ~network scope) rows in
  let absent ((row : Export.shape Export.row), (descriptor : Discovery.descriptor)) =
    let exclude (name, flag) =
      if flag <> "notconfigured"
      then None
      else
        Some
          { scope = id
          ; name = row.name ^ "." ^ name
          ; origin = row.origin
          ; reason = "not configured"
          ; count = 1
          }
    in
    List.filter_map exclude descriptor.fields
  in
  { id; forms }, excluded @ List.concat_map absent rows
;;
