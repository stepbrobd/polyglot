open Polyglot
open Schema

let header plan schema =
  let t = data schema in
  let controls s =
    match Polyglot_nix.Plan.controls schema s with
    | [] -> None
    | fields -> Some (s.id, `Assoc fields)
  in
  let nix = List.filter_map controls t.scopes in
  [ "host", Schema_json.Encode.host t
  ; "source", Schema_json.Encode.source t
  ; "compiler", `String t.compiler
  ; "root", `String t.root
  ; "claims", Coverage.claims t
  ]
  @ (if nix = [] then [] else [ "nix", `Assoc nix ])
  @ Schema_json.Encode.language_fields t
  @ Option.fold
      ~none:[]
      ~some:(fun g -> [ "grammar", Schema_json.Encode.grammar g ])
      t.grammar
;;

let coverage t =
  let summarize s =
    let count relation =
      let matches f = Option.map (fun d -> d.relation) f.docs = relation in
      `Int (List.length (List.filter matches s.forms))
    in
    (* one entry can summarize a family of internal productions *)
    let excluded = List.filter (fun e -> e.scope = s.id) t.excluded in
    ( s.id
    , `Assoc
        (Coverage.counts s
         @ [ "forms", `Int (List.length s.forms)
           ; ( "excluded"
             , `Assoc
                 [ "entries", `Int (List.length excluded)
                 ; "units", `Int (List.fold_left (fun n e -> n + e.count) 0 excluded)
                 ] )
           ; "direct", count (Some Direct)
           ; "enclosing", count (Some Enclosing)
           ; "missing", count None
           ]) )
  in
  "coverage", `Assoc (List.map summarize t.scopes)
;;

let entries plan schema project =
  let t = data schema in
  let service = Polyglot_nix.Plan.service schema in
  let of_scope s =
    let of_form f =
      let info = ("scope", `String s.id) :: Schema_json.Encode.form f in
      let trace = Coverage.facts ~service plan s f in
      form_id s f, `Assoc (project f info trace)
    in
    List.map of_form s.forms
  in
  List.concat_map of_scope t.scopes
;;

let excluded schema =
  let t = data schema in
  "excluded", `List (List.map Coverage.exclusion t.excluded)
;;

let inventory ?cases plan schema =
  let t = data schema in
  let inspect _ info trace = trace @ List.remove_assoc "docs" info in
  let traces = entries plan schema inspect in
  `Assoc
    (header plan schema
     @ [ "inspection", `Int Schema_json.format
       ; coverage t
       ; "selected", `List (List.map (fun (id, _) -> `String id) traces)
       ; "trace", `Assoc traces
       ; excluded schema
       ]
     @
     match cases with
     | None -> []
     | Some entries ->
       [ "alternatives", `List (List.map Inventory.encode_entry (Lazy.force entries)) ])
;;

let options plan schema =
  let t = data schema in
  let source f =
    match t.url, f.origins with
    | Some base, o :: _ -> `String (Printf.sprintf "%s/%s#L%d" base o.path o.line)
    | _ -> `Null
  in
  let option f info trace = ("source", source f) :: ("trace", `Assoc trace) :: info in
  `Assoc
    (header plan schema
     @ [ coverage t; excluded schema; "options", `Assoc (entries plan schema option) ])
;;

(* compare the published target paths without replanning either input *)
let snapshot value =
  Source.protect (fun () ->
    let fields = Json.fields "inspection" value in
    let get = Json.get "inspection" fields in
    if Json.int "inspection" (get "inspection") <> Schema_json.format
    then Source.fail "unknown inspection format";
    let host = Json.record "host" [ "name"; "version" ] (get "host") in
    let url, files = Schema_json.Decode.source (get "source") in
    Schema.check_sources url files;
    let root = Json.string "root" (get "root") in
    let row (id, value) =
      let fields = Json.fields id value in
      let arg = Json.get id fields in
      let scope = Json.string id (arg "scope") in
      let name = Json.string id (arg "name") in
      if id <> scope ^ "." ^ name
      then Source.fail "inconsistent form in inspection: %s" id;
      let origins = List.map Schema_json.Decode.origin (Json.list id (arg "origins")) in
      Inventory.entry
        ~kind:"projection"
        ~scope
        ~origins
        name
        (List.remove_assoc "origins" fields)
    in
    let traces = Json.fields "trace" (get "trace") in
    let entries = List.map row traces in
    let exclusion value =
      let fields = Json.fields "exclusion" value in
      let arg = Json.get "exclusion" fields in
      Inventory.entry
        ~kind:"excluded"
        ~scope:(Json.string "scope" (arg "scope"))
        ~origins:[ Schema_json.Decode.origin (arg "origin") ]
        (Json.string "name" (arg "name"))
        (List.remove_assoc "origin" fields)
    in
    let excluded = List.map exclusion (Json.list "excluded" (get "excluded")) in
    let grammar =
      match List.assoc_opt "grammar" fields with
      | None -> []
      | Some value -> Inventory.grammar (Schema_json.Decode.grammar value)
    in
    let cases =
      match List.assoc_opt "alternatives" fields with
      | None -> []
      | Some values ->
        let known id = List.mem_assoc id traces in
        List.map (Inventory.decode_projection ~known) (Json.list "alternatives" values)
    in
    let header =
      let metadata =
        List.filter
          (fun (k, _) ->
             not
               (List.mem
                  k
                  [ "host"; "source"; "trace"; "excluded"; "alternatives"; "grammar" ]))
          fields
        @ Option.fold ~none:[] ~some:(fun url -> [ "url", `String url ]) url
      in
      Inventory.entry ~kind:"inspection" ~scope:"root" root metadata
    in
    Inventory.make
      ~files
      ~host:(Json.string "host" (host "name"))
      ~version:(Json.string "version" (host "version"))
      ~features:[]
      (header :: (entries @ grammar @ excluded @ cases @ List.map Inventory.file files)))
;;
