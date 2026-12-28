open Polyglot

type context =
  | Site
  | Global

type entry =
  { name : string
  ; previous : bool
  ; wrapped : bool
  ; callback : string
  ; body : string list
  ; origin : Schema.origin
  ; registration : Inventory.entry
  ; parser : Inventory.entry
  }

let language = "caddy"
let http = "caddyconfig/httpcaddyfile/httptype.go"
let parser = "caddyconfig/caddyfile/parse.go"
let lexer = "caddyconfig/caddyfile/lexer.go"

(* the registry supplies Go statement offsets, never replacement source text *)
let indent = Re.compile (Re.str "\n\t")

let registration files context (name, value) =
  if not (Schema.word name) then Source.fail "Invalid Caddy name %S" name;
  let get =
    Json.record
      name
      [ "callback"; "body"; "handler"; "line"; "last"; "path"; "previous" ]
      value
  in
  let text k = Json.string name (get k) in
  let path = text "path" in
  let wrapped = Json.bool name (get "handler") in
  let previous = Json.bool name (get "previous") in
  if (wrapped && context = Global) || (previous && context = Site)
  then Source.fail "Invalid Caddy callback metadata for %s" name;
  let callback = text "callback" in
  let line = Json.int name (get "line") in
  let last = Json.int name (get "last") in
  let package = "github.com/caddyserver/caddy/v2/" ^ Filename.dirname path in
  let fn =
    match String.split_last ~sep:"." callback with
    | Some (owner, fn)
      when owner = package && Schema.word fn && String.ends_with ~suffix:".go" path -> fn
    | _ -> Source.fail "Invalid Caddy callback for %s" name
  in
  let contents =
    match List.assoc_opt path files with
    | Some text -> text
    | None -> Source.fail "Missing Caddy source %s" path
  in
  let stale () = Source.fail "Stale Caddy callback for %s" name in
  if line < 1 || last < line then stale ();
  let all = String.split_on_char '\n' contents in
  let offset n =
    List.fold_left (fun pos line -> pos + String.length line + 1) 0 (List.take n all)
  in
  let lines = List.drop (line - 1) all in
  (* a multiline function ends at the first unindented brace in formatted Go *)
  (match lines with
   | header :: _ when String.starts_with ~prefix:("func " ^ fn ^ "(") header ->
     if last = line
     then (if not (String.ends_with ~suffix:"}" header) then stale ())
     else if List.find_index (String.equal "}") lines <> Some (last - line)
     then stale ()
   | _ -> stale ());
  let first = offset (line - 1)
  and stop = offset last - 1 in
  let statement offset = function
    | `List [ `Int start; `Int finish ]
      when offset <= start && start < finish && finish < stop ->
      ( finish
      , Re.replace_string indent ~by:"\n" (String.sub contents start (finish - start)) )
    | _ -> stale ()
  in
  let _, body = List.fold_left_map statement first (Json.list name (get "body")) in
  let origin = Schema.origin ~last path line in
  let kind, scope =
    match context with
    | Site -> "directive", "http"
    | Global -> "option", "global"
  in
  let row kind facts = Inventory.entry ~kind ~scope ~origins:[ origin ] name facts in
  let registration =
    row kind [ "callback", `String callback; "wrapped", `Bool wrapped ]
  in
  let parser =
    row
      "callback"
      [ "previous", `Bool previous
      ; "body", `String (Source.digest (String.concat "\n" body))
      ]
  in
  { name; previous; wrapped; callback; body; origin; registration; parser }
;;

let discover source =
  let version = String.trim (Source.read source "VERSION") in
  let input = Yojson.Safe.from_string (Source.read source "registry.json") in
  let get =
    Json.record "registry" [ "modules"; "directives"; "options"; "order"; "files" ] input
  in
  let files =
    Json.fields "files" (get "files")
    |> List.map (fun (path, sha) ->
      let content = Source.read source path in
      if Source.digest content <> Json.string path sha
      then Source.fail "Stale Caddy source %s" path;
      path, content)
  in
  List.iter
    (fun path ->
       if not (List.mem_assoc path files) then Source.fail "Missing Caddy source %s" path)
    [ http
    ; parser
    ; lexer
    ; "caddyconfig/httpcaddyfile/directives.go"
    ; "caddyconfig/caddyfile/dispenser.go"
    ];
  let modules =
    Json.list "modules" (get "modules")
    |> List.map (fun v ->
      Inventory.entry ~kind:"module" ~scope:language (Json.string "module" v) [])
  in
  let group key context =
    Json.fields key (get key)
    |> List.sort compare
    |> List.map (registration files context)
  in
  let sites = group "directives" Site
  and globals = group "options" Global in
  let order =
    Json.list "order" (get "order") |> List.map (Json.string "directive order")
  in
  if
    List.length order <> List.length (List.sort_uniq String.compare order)
    || not (List.for_all (fun name -> List.exists (fun d -> d.name = name) sites) order)
  then Source.fail "Invalid Caddy directive order";
  let sorting =
    Inventory.entry ~kind:"order" ~scope:"http" "default" [ "directives", get "order" ]
  in
  let files = Source.files source in
  let inventory =
    Inventory.make
      ~files
      ~host:language
      ~version
      ~features:[ "standard" ]
      ((sorting :: modules)
       @ List.concat_map (fun d -> [ d.registration; d.parser ]) (sites @ globals)
       @ List.map Inventory.file files)
  in
  version, sites, globals, inventory
;;

let read dir =
  Source.protect (fun () ->
    let _, _, _, inventory = discover (Source.create dir) in
    inventory)
;;
