include Schema_types

type t = candidate

let origin ?column ?last path line =
  { path; line; last = Option.value ~default:line last; column }
;;

let form ?(cardinality = Optional) ?docs ?review ~origins name args emit =
  { name; args; cardinality; emit; origins; docs; review }
;;

let data t = t

let build ?source_url ?profile recipe =
  { compiler = Version.value; recipe; source_url; profile }
;;

let form_id scope (form : form) = scope.id ^ "." ^ form.name

let scope t id =
  match List.find_opt (fun s -> s.id = id) t.scopes with
  | Some s -> s
  | None -> Source.fail "unknown scope %S in %s" id t.language
;;

let select t id =
  Source.protect (fun () ->
    let root = (scope t id).id in
    { t with root })
;;

let fail = Source.fail

module Names = Set.Make (String)

let distinct what names =
  let add seen name =
    if Names.mem name seen then fail "duplicate %s %S" what name;
    Names.add name seen
  in
  ignore (List.fold_left add Names.empty names)
;;

let text what s =
  if String.trim s = "" || String.contains s '\000' || not (String.is_valid_utf_8 s)
  then fail "invalid %s %S" what s
;;

let word s =
  s <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
         | _ -> false)
       s
;;

let name what s =
  if (not (word s)) || String.contains s '.' || s = "_module" || s = "_type"
  then fail "invalid %s %S" what s
;;

let check_origin t at o =
  if
    (not (List.mem_assoc o.path t.files))
    || o.line <= 0
    || o.last < o.line
    || Option.fold ~none:false ~some:(fun c -> c < 1) o.column
  then fail "%s has invalid source %s:%d-%d" at o.path o.line o.last
;;

let check_tokens at tokens =
  if tokens = [] || not (List.for_all word tokens) then fail "%s has invalid tokens" at;
  distinct (at ^ " token") tokens
;;

let check_kind at = function
  | Integer ranges ->
    let check prev (lo, hi) =
      if lo > hi || Option.fold ~none:false ~some:(fun p -> lo <= p) prev
      then fail "%s has reversed, overlapping or unsorted intervals" at;
      Some hi
    in
    if ranges = [] then fail "%s has no interval" at;
    ignore (List.fold_left check None ranges)
  | Boolean { yes; no } -> check_tokens at [ yes; no ]
  | Enum tokens -> check_tokens at tokens
  | Identifier { max_length } ->
    if max_length < 1 then fail "%s has an empty identifier domain" at
  | Word | Ipv4 | Block _ -> ()
;;

let check_form t scope (f : form) =
  let id = form_id scope f in
  name "form" f.name;
  if f.origins = [] then fail "%s has no source" id;
  List.iter (check_origin t id) f.origins;
  Option.iter
    (fun doc ->
       text "documentation" doc.text;
       text "manual anchor" doc.anchor;
       check_origin t id doc.origin)
    f.docs;
  Option.iter (text "review") f.review;
  let declared = List.map fst f.args in
  distinct (id ^ " argument") declared;
  List.iter
    (fun (arg, kind) ->
       name "argument" arg;
       check_kind (id ^ "." ^ arg) kind)
    f.args;
  let slots =
    List.filter_map
      (function
        | Argument arg -> Some arg
        | Literal s ->
          if String.contains s '\000' || not (String.is_valid_utf_8 s)
          then fail "%s has an invalid literal" id;
          None)
      f.emit
  in
  if
    not
      (List.exists
         (function
           | Literal s -> String.trim s <> ""
           | _ -> true)
         f.emit)
  then fail "%s has an empty template" id;
  if not (Polyglot_extracted.Template.complete String.equal declared slots)
  then
    fail
      "%s must use each argument once, got [%s] for [%s]"
      id
      (String.concat ", " slots)
      (String.concat ", " declared)
;;

let check_scopes t =
  distinct "scope" (List.map (fun s -> s.id) t.scopes);
  ignore (scope t t.root);
  let rec visit path done_ s =
    if Names.mem s.id path then fail "cyclic block reference at %s" s.id;
    if Names.mem s.id done_
    then done_
    else (
      let path = Names.add s.id path in
      List.iter (name "scope component") (String.split_on_char '.' s.id);
      distinct (s.id ^ " form") (List.map (fun (f : form) -> f.name) s.forms);
      List.iter (check_form t s) s.forms;
      let edge seen = function
        | _, Block id -> visit path seen (scope t id)
        | _ -> seen
      in
      List.fold_left
        (fun seen f -> List.fold_left edge seen f.args)
        (Names.add s.id done_)
        s.forms)
  in
  ignore (List.fold_left (visit Names.empty) Names.empty t.scopes)
;;

let check t =
  Source.protect (fun () ->
    name "language" t.language;
    text "version" t.version;
    text "compiler version" t.build.compiler;
    if t.build.recipe < 0 then fail "negative recipe revision";
    Option.iter (text "build profile") t.build.profile;
    Option.iter (text "source URL") t.build.source_url;
    distinct "path" (List.map fst t.files);
    List.iter
      (fun (path, hash) ->
         Source.check_path path;
         if
           String.length hash <> 64
           || not
                (String.for_all
                   (function
                     | '0' .. '9' | 'a' .. 'f' -> true
                     | _ -> false)
                   hash)
         then fail "invalid SHA-256 for %s" path)
      t.files;
    check_scopes t;
    List.iter
      (fun e ->
         let s = scope t e.scope in
         text "exclusion name" e.name;
         text "exclusion reason" e.reason;
         if e.count <= 0 then fail "invalid exclusion count for %s" e.name;
         if List.exists (fun (f : form) -> f.name = e.name) s.forms
         then fail "%s.%s both selected and excluded" e.scope e.name;
         check_origin t e.name e.origin)
      t.excluded;
    { t with
      files = List.sort compare t.files
    ; scopes = List.sort (fun a b -> String.compare a.id b.id) t.scopes
    })
;;
