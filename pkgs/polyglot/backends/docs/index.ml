open Polyglot
open Schema

let header t =
  [ "language", `String t.language
  ; "version", `String t.version
  ; "build", Schema_json.Encode.build t.build
  ; "root", `String t.root
  ]
  @ Schema_json.Encode.program_fields t.program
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
        [ "forms", `Int (List.length s.forms)
        ; "exclusion_entries", `Int (List.length excluded)
        ; "excluded_units", `Int (List.fold_left (fun n e -> n + e.count) 0 excluded)
        ; "direct", count (Some Direct)
        ; "enclosing", count (Some Enclosing)
        ; "missing", count None
        ] )
  in
  "coverage", `Assoc (List.map summarize t.scopes)
;;

let inventory schema =
  let t = data schema in
  let selected s = List.map (fun f -> `String (form_id s f)) s.forms in
  `Assoc
    (header t
     @ [ coverage t
       ; "selected", `List (List.concat_map selected t.scopes)
       ; "excluded", `List (List.map Schema_json.Encode.exclusion t.excluded)
       ])
;;

let options schema =
  let t = data schema in
  let source f =
    match t.build.source_url, f.origins with
    | Some base, o :: _ -> `String (Printf.sprintf "%s/%s#L%d" base o.path o.line)
    | _ -> `Null
  in
  let entries s =
    List.map
      (fun f ->
         let fields = Schema_json.Encode.form s f in
         let info = ("scope", `String s.id) :: ("source", source f) :: fields in
         form_id s f, `Assoc info)
      s.forms
  in
  `Assoc (header t @ [ coverage t; "options", `Assoc (List.concat_map entries t.scopes) ])
;;
