open Polyglot

let source_version source =
  let path = "configure.ac" in
  let markers =
    Source.read source path
    |> String.split_on_char '\n'
    |> List.filter (String.starts_with ~prefix:"m4_define([bind_VERSION_")
  in
  let component name line =
    let prefix = "m4_define([bind_VERSION_" ^ name ^ "], " in
    let suffix = ")dnl" in
    if not (String.starts_with ~prefix line && String.ends_with ~suffix line)
    then Source.fail "%s: expected BIND version component %s" path name;
    let offset = String.length prefix in
    let part =
      String.sub line offset (String.length line - offset - String.length suffix)
    in
    if name <> "EXTRA" && (part = "" || not (String.for_all Char.Ascii.is_digit part))
    then Source.fail "%s: invalid BIND version component %s" path name;
    part
  in
  match markers with
  | [ major; minor; patch; extra ] ->
    String.concat
      "."
      [ component "MAJOR" major; component "MINOR" minor; component "PATCH" patch ]
    ^ component "EXTRA" extra
  | _ -> Source.fail "%s: expected four BIND version markers" path
;;

module Clauses = Map.Make (struct
    type t = string * string

    (* cfg_parse_mapbody compares names case insensitively *)
    let compare (scope, a) (other, b) =
      let c = String.compare scope other in
      if c <> 0
      then c
      else String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)
    ;;
  end)

type codec =
  | Boolean
  | Uint32
  | Quoted
  | String
  | Sensitive
  | Unquoted
  | Bracketed
  | Optional_bracketed
  | Aml
  | Map
  | Named_map
  | Prefix_map
  | Tuple of (string * codec) list
  | Keyed of (string * codec) list
  | Keyword of
      { optional : bool
      ; name : string
      ; item : codec
      }
  | List of string * codec
  | Enum of string list
  | Other of string * string

type descriptor =
  { flags : string list
  ; codec : codec
  ; fields : (string * string) list (* nested fields with a flag *)
  }

type native =
  { descriptor : descriptor
  ; syntax : string
  ; exported : string list
  ; facts : Json.fields
  }

let insert label (scope, name) value entries =
  if Clauses.mem (scope, name) entries
  then Source.fail "duplicate BIND %s for %s.%s" label scope name;
  Clauses.add (scope, name) value entries
;;

let strings path get field =
  let values = Json.list path (get field) |> List.map (Json.string path) in
  if
    List.mem "" values
    || List.length values <> List.length (List.sort_uniq String.compare values)
  then Source.fail "%s: expected distinct nonempty %s" path field;
  values
;;

let flag_names =
  [ "multi", "may occur multiple times"
  ; "testonly", "test only"
  ; "experimental", "experimental"
  ; "obsolete", "obsolete"
  ; "deprecated", "deprecated"
  ]
;;

(* cfg_print_clauseflags omits callbacks, build availability is checked separately *)
let exported_flag path = function
  | "callback" | "notconfigured" | "ancient" | "nodoc" -> None
  | flag ->
    (match List.assoc_opt flag flag_names with
     | Some _ as name -> name
     | None -> Source.fail "%s: unknown BIND clause flag %S" path flag)
;;

let exported_flags path flags =
  List.filter_map (exported_flag path) flags |> List.sort String.compare
;;

let attributes = [ "type"; "codec"; "choices"; "fields"; "syntax" ]
let descriptor_fields = "name" :: "flags" :: attributes
let word s = Schema.word s && not (String.contains s '.')

(* derive syntax from the parser and its children, using cfg_print_grammar for opaque parsers *)
let rec decode ?(ancient = false) ?(allow_map = true) path get =
  let text k = Json.string path (get k) in
  let code = text "codec" in
  let invalid () = Source.fail "%s: invalid BIND descriptor for %s" path code in
  let keyed = code = "options-tuple" in
  let children = Json.list path (get "fields") in
  let last = List.length children - 1 in
  let child i value =
    let f = Json.record path descriptor_fields value in
    let name = Json.string path (f "name") in
    (* only the first positional label of a keyword tuple can contain spaces *)
    let names = if keyed && i = 0 then String.split_on_char ' ' name else [ name ] in
    if not (List.for_all word names) then invalid ();
    let child_path = path ^ "." ^ name in
    let flags = strings child_path f "flags" in
    List.iter
      (function
        | ("nodoc" | "experimental" | "notconfigured") when keyed && i > 0 -> ()
        | flag -> Source.fail "%s: unexpected BIND field flag %S" child_path flag)
      flags;
    let allow_map = allow_map && code = "tuple" && i = last in
    name, flags, decode ~allow_map child_path f
  in
  let fields = List.mapi child children in
  let names =
    List.map (fun (n, _, _) -> if keyed then String.lowercase_ascii n else n) fields
  in
  if List.length names <> List.length (List.sort_uniq String.compare names)
  then Source.fail "%s: duplicate BIND descriptor field" path;
  let zone = List.mem path [ "named.zone.options"; "view.zone.options" ] in
  if zone <> (code = "zone-map") || (text "type" = "" && not ancient) then invalid ();
  match code, strings path get "choices", fields, text "syntax" with
  | "boolean", [], [], "" -> Boolean, "<boolean>"
  | "uint32", [], [], "" -> Uint32, "<integer>"
  | "quoted", [], [], "" -> Quoted, "<quoted_string>"
  | "string", [], [], "" -> String, "<string>"
  | "sensitive", [], [], "" -> Sensitive, "<string>"
  | "unquoted", [], [], "" -> Unquoted, "<string>"
  | "bracketed", [], [], "" -> Bracketed, "{ <unspecified-text> }"
  | "optional-bracketed", [], [], "" -> Optional_bracketed, "[ { <unspecified-text> } ]"
  | "enum", (_ :: _ as choices), [], "" when List.for_all word choices ->
    Enum choices, "( " ^ String.concat " | " choices ^ " )"
  | ("map" | "zone-map"), [], [], "" when allow_map -> Map, "{}"
  | "named-map", [], [], "" when allow_map -> Named_map, "<string> {}"
  | "netprefix-map", [], [], "" when allow_map -> Prefix_map, "<netprefix> {}"
  | ("keyword" | "optional-keyword"), [], [ (name, _, (item, syntax)) ], "" ->
    let optional = code = "optional-keyword" in
    let syntax = name ^ " " ^ syntax in
    Keyword { optional; name; item }, if optional then "[ " ^ syntax ^ " ]" else syntax
  | ("tuple" | "options-tuple"), [], ((_, _, (_, first)) :: rest as fields), "" ->
    let codecs = List.map (fun (name, _, (codec, _)) -> name, codec) fields in
    (* cfg_doc_kv_tuple hides aliases. cfg_parse_kv_tuple accepts them in any order *)
    let field (name, flags, (_, syntax)) =
      if List.mem "nodoc" flags
      then None
      else if keyed
      then Some ("[ " ^ name ^ " " ^ syntax ^ " ]")
      else Some syntax
    in
    (* the parser accepts a field without build support and the daemon then stops *)
    let codecs =
      List.filter_map
        (fun ((_, flags, _), field) ->
           if List.mem "notconfigured" flags then None else Some field)
        (List.combine fields codecs)
    in
    ( (if keyed then Keyed codecs else Tuple codecs)
    , String.concat " " (first :: List.filter_map field rest) )
  | "list", [], [ ("item", _, (item, syntax)) ], "" ->
    let field = Json.get path (Json.fields path (List.hd children)) "type" in
    List (Json.string path field, item), "{ " ^ syntax ^ "; ... }"
  | ( "aml"
    , []
    , [ ("item", _, (Other ("address_match_element", _), "<address_match_element>")) ]
    , "" ) -> Aml, "{ <address_match_element>; ... }"
  | "other", [], [], syntax -> Other (text "type", Export.syntax syntax), syntax
  | _ -> invalid ()
;;

let rec flagged path get =
  let field value =
    let f = Json.record path descriptor_fields value in
    let name = Json.string path (f "name") in
    List.map (fun flag -> name, flag) (strings path f "flags") @ flagged path f
  in
  List.concat_map field (Json.list path (get "fields"))
;;

let zone_kind scope =
  match String.split_on_char '.' scope with
  | [ "zone"; kind ] -> Some kind
  | _ -> None
;;

let descriptors scopes version input =
  let get = Json.record "BIND descriptors" [ "version"; "clauses"; "source" ] input in
  let built = Json.string "version" (get "version") in
  if built <> version
  then Source.fail "BIND descriptor version %s differs from source %s" built version;
  let zones = List.filter_map zone_kind scopes |> List.filter (( <> ) "in-view") in
  let add map v =
    let f = Json.record "clause" ("scope" :: descriptor_fields) v in
    let scope = Json.string "scope" (f "scope") in
    let name = Json.string "name" (f "name") in
    let path = scope ^ "." ^ name in
    if not (word name) then Source.fail "%s: invalid BIND clause name" path;
    if not (List.mem scope scopes)
    then Source.fail "unknown BIND descriptor scope %S" scope;
    let flags = strings path f "flags" |> List.sort String.compare in
    let exported = exported_flags path flags in
    let codec, syntax = decode ~ancient:(List.mem "ancient" flags) path f in
    if Option.is_some (zone_kind scope) && name = "type"
    then (
      (* cfg_test accepts master and slave as aliases for two zone exports *)
      let canonical s = s <> "master" && s <> "slave" in
      match codec with
      | Enum values when List.sort String.compare (List.filter canonical values) = zones
        -> ()
      | _ -> Source.fail "%s: zone choices disagree with the zone exports" path);
    let fields = List.map (fun k -> k, f k) attributes in
    let facts = ("flags", `List (List.map (fun x -> `String x) flags)) :: fields in
    let syntax = Export.syntax syntax in
    let descriptor = { flags; codec; fields = flagged path f } in
    let native = { descriptor; exported; syntax; facts } in
    insert "descriptor" (scope, name) native map
  in
  List.fold_left add Clauses.empty (Json.list "clauses" (get "clauses"))
;;

let zone_registration scope name = (scope = "named" || scope = "view") && name = "zone"

let validate scope (row : Export.shape Export.row) { descriptor = d; exported; syntax; _ }
  =
  let name = row.name in
  let stale what =
    Source.fail
      "%s:%d: %s.%s disagrees with configured %s"
      row.origin.path
      row.origin.line
      scope
      name
      what
  in
  let header =
    Tuple
      [ "name", String; "class", Other ("optional_class", "[ <class> ]"); "options", Map ]
  in
  let check expected = if d.codec <> expected then stale "descriptor fields" in
  let zone = Option.is_some (zone_kind scope) in
  if row.body = [ Address_match_list ] then check Aml;
  (match scope, name with
   | "named", "options" -> check Map
   | ("named.key" | "view.key"), "secret" | "options", "cookie-secret" -> check Sensitive
   | "named", "acl" -> check (Tuple [ "name", String; "value", Aml ])
   | "named", "view" -> check header
   | ("named" | "view"), "zone" ->
     check header;
     if d.flags <> [ "multi"; "nodoc" ] then stale "zone registration"
   | ("options" | "view"), "check-names" ->
     (match d.codec with
      | Tuple [ ("type", Enum _); ("mode", Enum _) ] -> ()
      | _ -> stale "check-names tuple")
   | "zone.in-view", "in-view" -> check String
   | _, "file" when zone -> check Quoted
   | _, "check-names" when zone ->
     (match d.codec with
      | Enum _ -> ()
      | _ -> stale "check-names policy")
   | _ -> ());
  if (not (zone && name = "type")) && row.syntax <> syntax then stale ("syntax " ^ syntax);
  if not (zone_registration scope name)
  then (
    if List.mem "ancient" d.flags || List.mem "nodoc" d.flags then stale "visibility";
    let flags =
      List.filter (( <> ) "not configured") row.flags |> List.sort String.compare
    in
    if flags <> exported then stale "clause flags")
;;

(* documentation flags describe the exporting build, which can differ
   from the configured library *)
let clause ~configured (scope, name) (row : Export.shape Export.row option) descriptor =
  let discrepancy =
    match row, descriptor with
    | None, Some d when List.mem "ancient" d.descriptor.flags -> `Null
    | None, Some d when List.mem "nodoc" d.descriptor.flags -> `String "hidden"
    | None, _ -> Source.fail "missing BIND export for %s.%s" scope name
    | Some _, None when configured ->
      Source.fail "missing BIND descriptor for %s.%s" scope name
    | Some _, None -> `Null
    | Some r, Some d ->
      validate scope r d;
      if zone_registration scope name
      then `String "hidden"
      else (
        match
          List.mem "not configured" r.flags, List.mem "notconfigured" d.descriptor.flags
        with
        | true, false -> `String "build-enabled"
        | false, true -> `String "build-disabled"
        | _ -> `Null)
  in
  Some (row, descriptor, discrepancy)
;;

let join source version configured =
  let rows, headers = Export.read source in
  let known = "not configured" :: List.map snd flag_names in
  let add map (scope, (row : Export.shape Export.row)) =
    List.iter
      (fun flag ->
         if not (List.mem flag known)
         then Source.fail "%s.%s: unknown BIND export flag %S" scope row.name flag)
      row.flags;
    if List.length row.flags <> List.length (List.sort_uniq String.compare row.flags)
    then Source.fail "%s.%s: duplicate BIND export flag" scope row.name;
    insert "export" (scope, row.name) row map
  in
  let exports = List.fold_left add Clauses.empty rows in
  let exports, native =
    match configured with
    | None -> exports, Clauses.empty
    | Some json ->
      (* named and view hide zone, whose header comes from the zone exports *)
      let scopes =
        "options" :: "view" :: List.map fst rows |> List.sort_uniq String.compare
      in
      let header = snd (List.hd headers) in
      let registrations = [ "named", header; "view", header ] in
      List.fold_left add exports registrations, descriptors scopes version json
  in
  let clauses =
    Clauses.merge (clause ~configured:(Option.is_some configured)) exports native
  in
  Clauses.bindings clauses, headers
;;

let entry
      ((scope, name), ((row : Export.shape Export.row option), descriptor, discrepancy))
  =
  let origins, export =
    match row with
    | None -> [], `Null
    | Some r when discrepancy = `String "hidden" -> [ r.origin ], `Null
    | Some r ->
      let syntax =
        if String.ends_with ~suffix:"{ ... }" r.syntax
        then r.name ^ " " ^ r.syntax ^ ";"
        else r.text
      in
      ( [ r.origin ]
      , `Assoc
          [ "syntax", `String syntax
          ; "flags", `List (List.map (fun x -> `String x) r.flags)
          ] )
  in
  let native =
    match descriptor with
    | None -> `Null
    | Some d -> `Assoc d.facts
  in
  Inventory.entry
    ~origins
    ~kind:"clause"
    ~scope
    name
    [ "export", export; "descriptor", native; "discrepancy", discrepancy ]
;;

let unavailable descriptor =
  if List.mem "ancient" descriptor.flags
  then Some "ancient"
  else if List.mem "notconfigured" descriptor.flags
  then Some "not configured"
  else None
;;

type configured =
  { version : string
  ; scopes : Export.scope list
  ; rows : Export.scope -> (Export.shape Export.row * descriptor) list
  ; headers : (string * Export.shape Export.row) list
  ; registrations : ((string * string) * descriptor * Inventory.entry) list Lazy.t
  }

let configured ~origin source json =
  let version = source_version source in
  let clauses, headers = join source version (Some json) in
  let rows scope =
    let collect = function
      | (id, name), (maybe_export, Some d, _) when id = Export.id scope ->
        let row =
          match maybe_export with
          | Some row -> row
          | None ->
            Export.described
              ~origin:(origin scope name)
              ~name
              ~flags:d.exported
              ~syntax:d.syntax
        in
        Some (row, d.descriptor)
      | _ -> None
    in
    List.filter_map collect clauses
  in
  let scope = function
    | "named" -> Export.Named
    | "view" -> View
    | "options" -> Options
    | id ->
      (match zone_kind id with
       | Some kind -> Zone kind
       | None -> Nested id)
  in
  let scopes =
    List.map (fun ((id, _), _) -> scope id) clauses |> List.sort_uniq compare
  in
  let register ((id, (_, native, _)) as row) =
    match native with
    | Some d -> id, d.descriptor, entry row
    | None -> Source.fail "missing configured descriptor for %s.%s" (fst id) (snd id)
  in
  let registrations = lazy (List.map register clauses) in
  { version; scopes; rows; headers; registrations }
;;

let dependencies file =
  String.split_on_char '\n' [%blob "probe/sources"]
  |> List.filter_map (fun path ->
    match String.split_on_char '/' path with
    | [ "" ] -> None
    | ("lib" | "bin") :: scope :: _ -> Some (file scope path)
    | _ -> Source.fail "invalid BIND probe input %s" path)
;;

(* compare the probe and source snapshots only when deriving constructors *)
let verify source descriptors =
  let at = "BIND descriptors" in
  let fields =
    Json.record
      "probe source"
      [ "files" ]
      (Json.get at (Json.fields at descriptors) "source")
  in
  let paths = dependencies (fun _ path -> path) in
  let files = Json.record "probe files" paths (fields "files") in
  List.iter
    (fun path ->
       if Json.string path (files path) <> Source.digest (Source.read source path)
       then Source.fail "%s: stale BIND probe" path)
    paths
;;

let read ?configured dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = source_version source in
    let features =
      if Option.is_some configured then [ "exports"; "descriptors" ] else [ "exports" ]
    in
    let clauses, _ = join source version configured in
    let clauses = List.map entry clauses in
    let file scope path =
      let hash = Source.digest (Source.read source path) in
      Inventory.entry ~kind:"source" ~scope path [ "sha256", `String hash ]
    in
    let probe input =
      let facts =
        Json.fields "BIND descriptors" input
        |> List.remove_assoc "version"
        |> List.remove_assoc "clauses"
      in
      Inventory.entry ~kind:"probe" ~scope:"isccfg" "descriptors" facts
    in
    let files = dependencies file @ List.map probe (Option.to_list configured) in
    Inventory.make ~host:"bind" ~version ~features (files @ clauses))
;;
