module Entries = Map.Make (struct
    type t = string * string * string

    let compare = compare
  end)

type entry =
  { kind : string
  ; scope : string
  ; name : string
  ; origins : Schema.origin list
  ; facts : Json.t
  }

type t =
  { host : string
  ; version : string
  ; features : string list
  ; entries : entry Entries.t
  }

let label what s =
  if String.trim s = "" || String.contains s '\000' || not (String.is_valid_utf_8 s)
  then Source.fail "invalid inventory %s %S" what s;
  s
;;

(* object field order is incidental. Array order, including repeated
   arguments and actions, is observable unless normalized by a reader. *)
let rec canonical at (v : Json.t) : Json.t =
  match v with
  | `Assoc _ ->
    let field (name, value) = label "field" name, canonical at value in
    `Assoc (List.map field (Json.fields at v) |> List.sort compare)
  | `List xs -> `List (List.map (canonical at) xs)
  | `String _ -> `String (Json.string at v)
  | `Float _ -> Json.mismatch at "an integral or textual fact" v
  | `Intlit s ->
    (match int_of_string_opt s with
     | Some n -> `Int n
     | None -> v)
  | `Null | `Int _ | `Bool _ -> v
;;

let entry ?(origins = []) ~kind ~scope name facts =
  List.iter
    (fun (o : Schema.origin) ->
       Source.check_path o.path;
       if
         o.line < 1
         || o.last < o.line
         || Option.fold ~none:false ~some:(fun c -> c < 1) o.column
       then Source.fail "%s has invalid origin %s:%d" name o.path o.line)
    origins;
  { kind = label "kind" kind
  ; scope = label "scope" scope
  ; name = label "name" name
  ; origins
  ; facts = canonical name (`Assoc facts)
  }
;;

type projection =
  | Outside of string
  | Gap of string
  | Cited of string list
  | Constructor of string list

let project ?(citations = []) e state =
  let status, forms, reason =
    match state with
    | Outside why -> "outside", [], [ "reason", `String why ]
    | Gap why -> "gap", [], [ "reason", `String why ]
    | Cited [] | Constructor [] -> Source.fail "missing projection for %s" e.name
    | Cited ids -> "cited", ids, []
    | Constructor ids -> "constructor", ids, []
  in
  let ids xs =
    `List (List.sort_uniq String.compare xs |> List.map (fun id -> `String id))
  in
  let cited =
    match citations, state with
    | [], _ -> []
    | _, Constructor _ -> [ "citations", ids citations ]
    | _ -> Source.fail "invalid additional citations for %s" e.name
  in
  let fields = [ "status", `String status; "forms", ids forms ] @ cited @ reason in
  let facts = ("projection", `Assoc fields) :: Json.fields e.name e.facts in
  { e with facts = canonical e.name (`Assoc facts) }
;;

let make ?files ~host ~version ~features entries =
  let add map e =
    Option.iter
      (fun files ->
         List.iter
           (fun (o : Schema.origin) ->
              if not (List.mem_assoc o.path files)
              then Source.fail "%s cites missing source %S" e.name o.path)
           e.origins)
      files;
    let id = e.kind, e.scope, e.name in
    if Entries.mem id map
    then Source.fail "duplicate inventory %s in %s: %s" e.kind e.scope e.name;
    Entries.add id e map
  in
  let sorted = List.map (label "feature") features |> List.sort_uniq String.compare in
  if List.length sorted <> List.length features
  then Source.fail "duplicate inventory feature";
  { host = label "host" host
  ; version = label "version" version
  ; features = sorted
  ; entries = List.fold_left add Entries.empty entries
  }
;;

(* line shifts affect provenance, not the identity of a form *)
let file (path, hash) =
  entry ~kind:"source" ~scope:"files" path [ "sha256", `String hash ]
;;

let rec group same = function
  | [] -> []
  | x :: xs ->
    let near, rest = List.partition (same x) xs in
    (x :: near) :: group same rest
;;

let grammar (g : Schema.grammar) =
  let branch lhs tag = lhs ^ " ->" ^ if tag = "" then "" else " " ^ tag in
  let token (name, k) =
    entry
      ~kind:"terminal"
      ~scope:"grammar"
      name
      [ "syntax", Schema_json.Encode.terminal k ]
  in
  let rule (lhs, branches) =
    List.map
      (fun (p : Schema.production) ->
         entry
           ~kind:"branch"
           ~scope:lhs
           ~origins:[ p.origin ]
           (branch lhs p.tag)
           [ "symbols", `List (List.map (fun s -> `String s) p.symbols)
           ; "tag", `String p.tag
           ])
      branches
  in
  (* a method has one entry for all its receivers *)
  let signature overloads =
    let (s : Schema.signature) = List.hd overloads in
    entry
      ~kind:"signature"
      ~scope:s.symbol
      ~origins:(List.map (fun (s : Schema.signature) -> s.origin) overloads)
      (branch s.symbol s.tag)
      [ "types", `List (List.map (fun s -> `Assoc (Schema_json.Encode.types s)) overloads)
      ]
  in
  let same (a : Schema.signature) (b : Schema.signature) =
    a.symbol = b.symbol && a.tag = b.tag
  in
  List.map token g.tokens
  @ List.concat_map rule g.rules
  @ List.map signature (group same g.signatures)
;;

let of_schema schema =
  let open Schema in
  let data = data schema in
  let of_scope scope =
    let order = List.map (fun (f : form) -> `String f.name) scope.forms in
    let header = entry ~kind:"scope" ~scope:scope.id scope.id [ "order", `List order ] in
    let of_form (f : form) =
      let origins =
        f.origins @ List.map (fun (d : doc) -> d.origin) (Option.to_list f.docs)
      in
      let facts =
        Schema_json.Encode.form f
        |> List.remove_assoc "origins"
        |> List.map (function
          | "docs", `Assoc fields -> "docs", `Assoc (List.remove_assoc "origin" fields)
          | other -> other)
      in
      entry ~kind:"form" ~scope:scope.id ~origins f.name facts
    in
    header :: List.map of_form scope.forms
  in
  let excluded e =
    entry
      ~kind:"excluded"
      ~scope:e.scope
      ~origins:[ e.origin ]
      e.name
      [ "reason", `String e.reason; "count", `Int e.count ]
  in
  let header =
    entry
      ~kind:"schema"
      ~scope:"root"
      data.language
      ([ "root", `String data.root; "compiler", `String data.compiler ]
       @ Option.fold ~none:[] ~some:(fun url -> [ "url", `String url ]) data.url
       @ Schema_json.Encode.language_fields data)
  in
  Source.protect (fun () ->
    make
      ~host:data.language
      ~version:data.version
      ~features:[]
      (header
       :: (List.concat_map of_scope data.scopes
           @ List.concat_map grammar (Option.to_list data.grammar)
           @ List.map excluded data.excluded
           @ List.map file data.files)))
;;

let identity e =
  [ "kind", `String e.kind; "scope", `String e.scope; "name", `String e.name ]
;;

let encode_entry e =
  `Assoc
    (identity e
     @ [ "origins", `List (List.map Schema_json.Encode.origin e.origins)
       ; "facts", e.facts
       ])
;;

let strings xs = `List (List.map (fun x -> `String x) xs)

let encode t : Json.t =
  `Assoc
    [ "inventory", `Int 1
    ; "host", `String t.host
    ; "version", `String t.version
    ; "features", strings t.features
    ; ( "entries"
      , `List (List.map (fun (_, e) -> encode_entry e) (Entries.bindings t.entries)) )
    ]
;;

let decode_entry v =
  let f = Json.record "entry" [ "kind"; "scope"; "name"; "origins"; "facts" ] v in
  let text k = Json.string k (f k) in
  let origins = List.map Schema_json.Decode.origin (Json.list "origins" (f "origins")) in
  entry
    ~origins
    ~kind:(text "kind")
    ~scope:(text "scope")
    (text "name")
    (Json.fields "facts" (f "facts"))
;;

let decode_projection ~known v =
  let e = decode_entry v in
  let fields = Json.fields e.name e.facts in
  let projection = Json.get e.name fields "projection" |> Json.fields e.name in
  let get = Json.get e.name projection in
  let links key = Json.list e.name (get key) |> List.map (Json.string e.name) in
  let forms = links "forms" in
  let citations =
    if List.mem_assoc "citations" projection then links "citations" else []
  in
  List.iter
    (fun id -> if not (known id) then Source.fail "%s cites missing form %s" e.name id)
    (forms @ citations);
  let reason () = label "reason" (Json.string e.name (get "reason")) in
  let status =
    match get "status" with
    | `String "constructor" -> Constructor forms
    | `String "cited" -> Cited forms
    | `String "gap" -> Gap (reason ())
    | `String "outside" -> Outside (reason ())
    | _ -> Source.fail "unknown projection status for %s" e.name
  in
  let raw = { e with facts = `Assoc (List.remove_assoc "projection" fields) } in
  if e <> project ~citations raw status
  then Source.fail "inconsistent projection for %s" e.name;
  e
;;

let decode value =
  Source.protect (fun () ->
    let f =
      Json.record
        "inventory"
        [ "inventory"; "host"; "version"; "features"; "entries" ]
        value
    in
    let version = Json.int "inventory" (f "inventory") in
    if version <> 1 then Source.fail "unsupported inventory format %d" version;
    make
      ~host:(Json.string "host" (f "host"))
      ~version:(Json.string "version" (f "version"))
      ~features:(List.map (Json.string "feature") (Json.list "features" (f "features")))
      (List.map decode_entry (Json.list "entries" (f "entries"))))
;;

(* Release manuals include their version in every link. A wording, role or
   schema change stays visible in the main comparison even when links move. *)
let link_only e f =
  let split entry =
    match entry.facts with
    | `Assoc fields when entry.kind = "form" ->
      (match List.assoc_opt "docs" fields with
       | Some (`Assoc docs) ->
         (match List.assoc_opt "anchor" docs with
          | Some (`String _ as anchor) ->
            Some
              (anchor, (List.remove_assoc "anchor" docs, List.remove_assoc "docs" fields))
          | _ -> None)
       | _ -> None)
    | _ -> None
  in
  match split e, split f with
  | Some (a, x), Some (b, y) when x = y && a <> b ->
    Some
      (`Assoc
          (identity e
           @ [ "before", a; "after", b; "relocated", `Bool (e.origins <> f.origins) ]))
  | _ -> None
;;

let diff before after =
  let only a b =
    Entries.filter (fun id _ -> not (Entries.mem id b.entries)) a.entries
    |> Entries.bindings
    |> List.map (fun (_, e) -> encode_entry e)
  in
  let compare_entry id e ((changed, links, moved, same) as acc) =
    match Entries.find_opt id after.entries with
    | None -> acc
    | Some f when e.facts <> f.facts ->
      (match link_only e f with
       | Some entry -> changed, entry :: links, moved, same
       | None ->
         let side x =
           `Assoc
             [ "facts", x.facts
             ; "origins", `List (List.map Schema_json.Encode.origin x.origins)
             ]
         in
         let change = `Assoc (identity e @ [ "before", side e; "after", side f ]) in
         change :: changed, links, moved, same)
    | Some f when e.origins <> f.origins -> changed, links, moved + 1, same
    | Some _ -> changed, links, moved, same + 1
  in
  if before.host <> after.host
  then Error (Printf.sprintf "cannot compare %s with %s" before.host after.host)
  else (
    let changed, links, moved, same =
      Entries.fold compare_entry before.entries ([], [], 0, 0)
    in
    let profile t =
      `Assoc [ "version", `String t.version; "features", strings t.features ]
    in
    Ok
      (`Assoc
          [ "host", `String before.host
          ; "before", profile before
          ; "after", profile after
          ; "added", `List (only after before)
          ; "removed", `List (only before after)
          ; "changed", `List (List.rev changed)
          ; "links", `List (List.rev links)
          ; "relocated", `Int moved
          ; "unchanged", `Int same
          ]))
;;
