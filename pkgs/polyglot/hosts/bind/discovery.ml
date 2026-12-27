open Polyglot

module Clauses = Map.Make (struct
    type t = string * string

    let compare = compare
  end)

type descriptor =
  { flags : string list
  ; fields : Json.fields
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
    let codec = text "codec" in
    let choices = strings "choices" in
    let valid_codec =
      match codec with
      | "enum" -> choices <> []
      | "boolean" | "uint32" | "other" -> choices = []
      | _ -> false
    in
    if (not valid_codec) || (text "type" = "" && not (List.mem "ancient" flags))
    then Source.fail "%s.%s: invalid BIND descriptor for %s" scope name codec;
    let fields =
      [ "type", f "type"
      ; "codec", f "codec"
      ; "choices", f "choices"
      ; "flags", `List (List.map (fun x -> `String x) flags)
      ]
    in
    insert "descriptor" (scope, name) { flags; fields } map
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
    match row, descriptor with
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
    | Some d -> `Assoc d.fields
  in
  Some
    (Inventory.entry
       ~origins
       ~kind:"clause"
       ~scope
       name
       [ "export", export; "descriptor", native; "discrepancy", discrepancy ])
;;

let read ?configured dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Recipe.source_version source in
    let native, features =
      match configured with
      | None -> Clauses.empty, [ "exports" ]
      | Some json -> descriptors version json, [ "exports"; "descriptors" ]
    in
    let clauses =
      Clauses.merge
        (clause ~configured:(Option.is_some configured))
        (exports source)
        native
      |> Clauses.bindings
      |> List.map snd
    in
    let file path =
      let hash = Source.digest (Source.read source path) in
      Inventory.entry ~kind:"source" ~scope:"isccfg" path [ "sha256", `String hash ]
    in
    let files =
      List.map
        file
        [ "lib/isccfg/check.c"
        ; "lib/isccfg/namedconf.c"
        ; "lib/isccfg/parser.c"
        ; "lib/isccfg/include/isccfg/check.h"
        ; "lib/isccfg/include/isccfg/grammar.h"
        ]
    in
    Inventory.make ~host:"bind" ~version ~features (files @ clauses))
;;
