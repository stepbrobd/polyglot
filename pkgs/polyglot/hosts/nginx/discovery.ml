open Polyglot

let language = "nginx"

type slot =
  | Flag
  | Number of int64 * int64
  | Size
  | Offset
  | Milliseconds
  | Seconds
  | Text
  | Texts
  | Pair
  | Choice of string list
  | Mask of string list
  | Custom

type directive =
  { name : string
  ; owner : string
  ; kind : int
  ; flags : int
  ; least : int
  ; most : int option
  ; slot : slot
  ; field : string
  ; successor : string option
  ; setter : Setter.t
  ; once : bool
  ; origin : Schema.origin
  ; row : Inventory.entry
  }

(* an entry of a table in the source *)
type row =
  { name : string
  ; flags : string list
  ; setter : string
  ; origin : Schema.origin
  }

type t =
  { version : string
  ; source : Source.t
  ; constants : (string * int) list
  ; units : (string * (string * int64) list) list
    (** of the parsers for sizes and times *)
  ; directives : directive list
  ; absent : (string * row list) list (** the modules that the build leaves out *)
  ; manuals : string list
  ; inventory : Inventory.t Lazy.t
  }

type file =
  { path : string
  ; text : string
  }

let headers =
  [ "src/core/ngx_conf_file.h"
  ; "src/event/ngx_event.h"
  ; "src/http/ngx_http_config.h"
  ; "src/mail/ngx_mail.h"
  ; "src/stream/ngx_stream.h"
  ]
;;

let line text offset =
  let rec count n i =
    match String.index_from_opt text i '\n' with
    | Some j when j < offset -> count (n + 1) (j + 1)
    | _ -> n
  in
  count 1 0
;;

let span file (first, last) =
  Schema.origin ~last:(line file.text last) file.path (line file.text first)
;;

let constants source =
  let define =
    Re.Perl.compile_pat {|#define[ \t]+(NGX_[A-Z0-9_]+)[ \t]+(0x[0-9a-fA-F]+)[ \t\n]|}
  in
  List.concat_map
    (fun path ->
       Re.all define (Source.read source path)
       |> List.map (fun m -> Re.Group.get m 1, int_of_string (Re.Group.get m 2)))
    headers
;;

let constant constants name =
  match List.assoc_opt name constants with
  | Some n -> n
  | None -> Source.fail "Missing nginx constant %s" name
;;

let entry =
  Re.Perl.compile_pat
    {|\{[ \n\t]*ngx_string\("([^"]+)"\),([A-Z0-9_|\n\t ]+),[ \n\t]*([a-zA-Z0-9_]+),[^}]*\}|}
;;

let flags = Re.Perl.compile_pat {|[|\n\t ]+|}

(* the entries of one table in the source, with those that the build leaves out *)
let table files owner =
  let holder =
    Re.Perl.compile_pat
      ("\\b" ^ owner ^ {|\s*=\s*\{\s*NGX_MODULE_V1,\s*&?[a-zA-Z0-9_]+,\s*([a-z0-9_]+),|})
  in
  let find file = Option.map (fun m -> file, m) (Re.exec_opt holder file.text) in
  match List.filter_map find files with
  | [ (file, m) ] ->
    let name = Re.Group.get m 1 in
    let start = Re.Perl.compile_pat ("ngx_command_t\\s+" ^ name ^ "\\[\\]\\s*=\\s*\\{") in
    (match Re.exec_opt start file.text with
     | None -> Source.fail "Missing directive table %s" name
     | Some m ->
       let pos = Re.Group.stop m 0 in
       let stop = Re.exec ~pos (Re.compile (Re.str "ngx_null_command")) file.text in
       let len = Re.Group.start stop 0 - pos in
       let row m =
         { name = Re.Group.get m 1
         ; flags = Re.split flags (Re.Group.get m 2)
         ; setter = Re.Group.get m 3
         ; origin = span file (Re.Group.offset m 0)
         }
       in
       file.path, List.map row (Re.all ~pos ~len entry file.text))
  | _ -> Source.fail "Expected one definition of module %s" owner
;;

let shared kind = "ngx_conf_set_" ^ kind ^ "_slot"

let slot at get =
  let texts key = List.map (Json.string at) (Json.list at (get key)) in
  match get "slot" with
  | `Null -> Custom
  | kind ->
    (match Json.string at kind with
     | "flag" -> Flag
     | "str" -> Text
     | "str_array" -> Texts
     | "keyval" -> Pair
     | "size" -> Size
     | "off" -> Offset
     | "msec" -> Milliseconds
     | "sec" -> Seconds
     | "enum" -> Choice (texts "tokens")
     | "bitmask" -> Mask (texts "tokens")
     | "num" ->
       (match get "bounds" with
        | `Null -> Number (0L, Int64.max_int)
        | `List [ low; high ] ->
          let low = Json.int64 at low
          and high = Json.int64 at high in
          Number (low, if high = -1L then Int64.max_int else high)
        | v -> Json.mismatch at "a pair of bounds" v)
     | s -> Source.fail "%s has unknown slot %S" at s)
;;

let arity constants at flags =
  let has name = flags land constant constants ("NGX_CONF_" ^ name) <> 0 in
  if has "ANY"
  then 0, None
  else if has "FLAG"
  then 1, Some 1
  else if has "1MORE"
  then 1, None
  else if has "2MORE"
  then 2, None
  else (
    let takes n = has (if n = 0 then "NOARGS" else Printf.sprintf "TAKE%d" n) in
    let counts = List.filter takes (List.init 8 Fun.id) in
    match counts with
    | [] -> Source.fail "%s takes no number of arguments" at
    | least :: _ ->
      let most = List.nth counts (List.length counts - 1) in
      if most - least + 1 <> List.length counts
      then Source.fail "%s takes separate numbers of arguments" at;
      least, Some most)
;;

let discover dir =
  let source = Source.create dir in
  let version = String.trim (Source.read source "VERSION") in
  let registry = Yojson.Safe.from_string (Source.read source "registry.json") in
  let get =
    Json.record "registry" [ "sources"; "manuals"; "units"; "modules" ] registry
  in
  let paths key = List.map (Json.string key) (Json.list key (get key)) in
  let files =
    List.map
      (fun path ->
         let text = Source.read source path in
         { path; text = Polyglot_c.active ~keep_literals:true ~path text })
      (paths "sources")
  in
  let constants = constants source in
  let units =
    let unit = function
      | `List [ name; value ] -> Json.string "unit" name, Json.int64 "unit" value
      | v -> Json.mismatch "unit" "a name with its value" v
    in
    Json.fields "units" (get "units")
    |> List.map (fun (key, values) -> key, List.map unit (Json.list key values))
  in
  let functions =
    List.concat_map (fun f -> Setter.all ~path:f.path ~span:(span f) f.text) files
  in
  (* a static function of the same file comes first *)
  let find path name =
    let named = List.filter (fun (f : Setter.t) -> f.name = name) functions in
    match List.filter (fun (f : Setter.t) -> f.at.path = path) named, named with
    | [ f ], _ | [], [ f ] -> Some f
    | _ -> None
  in
  let read owner kind path rows value =
    let known =
      [ "name"; "type"; "field"; "slot"; "tokens"; "bounds"; "successor"; "handler" ]
    in
    let defaults =
      List.map (fun k -> k, `Null) [ "slot"; "tokens"; "bounds"; "successor"; "handler" ]
    in
    let get = Json.record ~defaults owner known value in
    let name = Json.string owner (get "name") in
    let at = owner ^ "." ^ name in
    if not (Schema.word name) then Source.fail "Invalid nginx directive %S" at;
    (* conditional entries of the source are missing in the registry, never the reverse *)
    let rec locate = function
      | row :: rest when row.name = name -> row, rest
      | _ :: rest -> locate rest
      | [] -> Source.fail "Stale nginx directive %s" at
    in
    let { setter; origin; _ }, rows = locate rows in
    let setter =
      match find path setter with
      | Some f -> f
      | None -> Source.fail "Expected one definition of the nginx setter %s" setter
    in
    let slot = slot at get in
    let known =
      match get "slot" with
      | `Null ->
        (not (String.starts_with ~prefix:"ngx_conf_set_" setter.name))
        || List.mem setter.name (List.map shared [ "bufs"; "path"; "access" ])
      | kind -> setter.name = shared (Json.string at kind)
    in
    if not known then Source.fail "Stale nginx setter for %s" at;
    let once = Setter.once (find path) setter in
    let flags = Json.int at (get "type") in
    let least, most = arity constants at flags in
    let field = Json.string at (get "field") in
    let optional key = if get key = `Null then [] else [ key, get key ] in
    let row =
      Inventory.entry
        ~kind:"directive"
        ~scope:owner
        ~origins:[ origin ]
        name
        ([ "flags", `Int flags
         ; "setter", `String setter.name
         ; "body", `String (Source.digest setter.body)
         ; "once", `Bool once
         ; "field", `String field
         ]
         @ List.concat_map optional [ "slot"; "tokens"; "bounds"; "successor"; "handler" ]
        )
    in
    ( rows
    , { name
      ; owner
      ; kind
      ; flags
      ; least
      ; most
      ; slot
      ; field
      ; successor =
          (match get "successor" with
           | `Null -> None
           | v -> Some (Json.string at v))
      ; setter
      ; once
      ; origin
      ; row
      } )
  in
  let modules =
    List.map
      (fun value ->
         let get = Json.record "module" [ "name"; "type"; "directives" ] value in
         let owner = Json.string "module" (get "name") in
         let kind = Json.int owner (get "type") in
         let entries = Json.list owner (get "directives") in
         let directives =
           if entries = []
           then []
           else (
             let path, rows = table files owner in
             snd (List.fold_left_map (read owner kind path) rows entries))
         in
         owner, directives)
      (Json.list "modules" (get "modules"))
  in
  let directives = List.concat_map snd modules in
  let absent =
    let holder =
      Re.Perl.compile_pat
        {|\bngx_module_t\s+(ngx_[a-z0-9_]+)\s*=\s*\{\s*NGX_MODULE_V1,\s*&?[a-zA-Z0-9_]+,\s*ngx_|}
    in
    List.concat_map (fun f -> Re.all holder f.text) files
    |> List.map (fun m -> Re.Group.get m 1)
    |> List.filter (fun owner -> not (List.mem_assoc owner modules))
    |> List.map (fun owner -> owner, snd (table files owner))
  in
  let inventory =
    lazy
      (let files = Source.files source in
       Inventory.make
         ~files
         ~host:language
         ~version
         ~features:[]
         (List.map
            (fun (name, _) -> Inventory.entry ~kind:"module" ~scope:language name [])
            modules
          @ List.map (fun d -> d.row) directives
          @ List.map Inventory.file files))
  in
  { version
  ; source
  ; constants
  ; units
  ; directives
  ; absent
  ; manuals = paths "manuals"
  ; inventory
  }
;;

let read dir = Source.protect (fun () -> Lazy.force (discover dir).inventory)
