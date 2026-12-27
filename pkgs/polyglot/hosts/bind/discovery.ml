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

    let compare = compare
  end)

type codec =
  | Boolean
  | Uint32
  | Enum of string list
  | Other of string

type descriptor =
  { flags : string list
  ; codec : codec
  }

let insert label (scope, name) value entries =
  if Clauses.mem (scope, name) entries
  then Source.fail "duplicate BIND %s for %s.%s" label scope name;
  Clauses.add (scope, name) value entries
;;

let descriptors version input =
  let get = Json.record "BIND descriptors" [ "version"; "clauses" ] input in
  let built = Json.string "version" (get "version") in
  if built <> version
  then Source.fail "BIND descriptor version %s differs from source %s" built version;
  let add map v =
    let f =
      Json.record "clause" [ "scope"; "name"; "type"; "codec"; "flags"; "choices" ] v
    in
    let text k = Json.string k (f k) in
    let scope = text "scope"
    and name = text "name" in
    if not (List.mem scope [ "named"; "options"; "zone.primary" ])
    then Source.fail "unknown BIND descriptor scope %S" scope;
    let strings k =
      let xs = Json.list k (f k) |> List.map (Json.string k) in
      if
        List.exists (( = ) "") xs
        || List.length xs <> List.length (List.sort_uniq String.compare xs)
      then Source.fail "%s.%s: expected distinct nonempty %s" scope name k;
      xs
    in
    let flags = strings "flags" |> List.sort String.compare in
    let name_of_type = text "type" in
    let invalid () =
      Source.fail "%s.%s: invalid BIND descriptor for %s" scope name (text "codec")
    in
    if name_of_type = "" && not (List.mem "ancient" flags) then invalid ();
    let codec =
      match text "codec", strings "choices" with
      | "boolean", [] -> Boolean
      | "uint32", [] -> Uint32
      | "enum", (_ :: _ as choices) -> Enum choices
      | "other", [] -> Other name_of_type
      | _ -> invalid ()
    in
    let fields =
      [ "type", f "type"
      ; "codec", f "codec"
      ; "choices", f "choices"
      ; "flags", `List (List.map (fun x -> `String x) flags)
      ]
    in
    insert "descriptor" (scope, name) ({ flags; codec }, fields) map
  in
  List.fold_left add Clauses.empty (Json.list "clauses" (get "clauses"))
;;

let exports source =
  let add scope rows initial =
    List.fold_left
      (fun map (row : Export.shape Export.row) ->
         insert "export" (scope, row.name) row map)
      initial
      rows
  in
  let options = Source.read source (Export.path Options) in
  let zone = Source.read source (Export.path Primary_zone) in
  Clauses.empty
  |> add "named" (Export.named options)
  |> add "options" (Export.parse Options options)
  |> add "zone.primary" (Export.parse Primary_zone zone)
;;

(* documentation flags describe the exporting build, which can differ
   from the configured library *)
let clause ~configured (scope, name) (row : Export.shape Export.row option) descriptor =
  let discrepancy =
    match row, Option.map fst descriptor with
    | None, Some d when List.mem "ancient" d.flags -> `Null
    | None, Some d when List.mem "nodoc" d.flags -> `String "hidden"
    | None, _ -> Source.fail "missing BIND export for %s.%s" scope name
    | Some _, None when configured ->
      Source.fail "missing BIND descriptor for %s.%s" scope name
    | Some _, None -> `Null
    | Some r, Some d ->
      if List.mem "ancient" d.flags || List.mem "nodoc" d.flags
      then Source.fail "unexpected BIND export for hidden %s.%s" scope name;
      if List.mem "may occur multiple times" r.flags <> List.mem "multi" d.flags
      then
        Source.fail
          "BIND export and descriptor disagree on repetition for %s.%s"
          scope
          name;
      (match List.mem "not configured" r.flags, List.mem "notconfigured" d.flags with
       | true, false -> `String "build-enabled"
       | false, true -> `String "build-disabled"
       | _ -> `Null)
  in
  Some (row, descriptor, discrepancy)
;;

let join source version configured =
  let native =
    match configured with
    | None -> Clauses.empty
    | Some json -> descriptors version json
  in
  Clauses.merge (clause ~configured:(Option.is_some configured)) (exports source) native
  |> Clauses.bindings
;;

let configured source json =
  let version = source_version source in
  let clauses = join source version (Some json) in
  let rows scope =
    let collect = function
      | (id, _), (Some row, Some (desc, _), _) when id = Export.id scope ->
        Some (row, desc)
      | _ -> None
    in
    List.filter_map collect clauses
  in
  version, rows
;;

let entry
      ((scope, name), ((row : Export.shape Export.row option), descriptor, discrepancy))
  =
  let origins, export =
    match row with
    | None -> [], `Null
    | Some r ->
      let syntax =
        if scope = "named" && name = "options" then "options { ... };" else r.text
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
    | Some (_, fields) -> `Assoc fields
  in
  Inventory.entry
    ~origins
    ~kind:"clause"
    ~scope
    name
    [ "export", export; "descriptor", native; "discrepancy", discrepancy ]
;;

let read ?configured dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = source_version source in
    let features =
      if Option.is_some configured then [ "exports"; "descriptors" ] else [ "exports" ]
    in
    let clauses = List.map entry (join source version configured) in
    let file scope path =
      let hash = Source.digest (Source.read source path) in
      Inventory.entry ~kind:"source" ~scope path [ "sha256", `String hash ]
    in
    let files =
      List.map
        (file "isccfg")
        [ "lib/isccfg/check.c"
        ; "lib/isccfg/namedconf.c"
        ; "lib/isccfg/parser.c"
        ; "lib/isccfg/include/isccfg/check.h"
        ; "lib/isccfg/include/isccfg/grammar.h"
        ]
      @ List.map (file "isc") [ "lib/isc/lex.c"; "lib/isc/parseint.c" ]
    in
    Inventory.make ~host:"bind" ~version ~features (files @ clauses))
;;
