open Polyglot

(* one directive of the reference *)
type entry =
  { path : string
  ; first : int
  ; last : int
  ; contexts : string list
  ; syntax : string
  ; text : string
  }

type tree =
  | Element of string * (string * string) list * tree list
  | Data of string

let entity = function
  | "nbsp" -> Some " "
  | "mdash" -> Some "-"
  | "ldquo" | "rdquo" -> Some "\""
  | "rsquo" -> Some "'"
  | _ -> None
;;

let words text =
  String.map
    (function
      | '\n' | '\t' -> ' '
      | c -> c)
    text
  |> String.split_on_char ' '
  |> List.filter (( <> ) "")
  |> String.concat " "
;;

let rec plain = function
  | Data s -> s
  | Element (_, _, children) -> String.concat "" (List.map plain children)
;;

(* the sentences before the first example, list or table *)
let rec inline = function
  | [] -> ""
  | Data s :: rest -> s ^ inline rest
  | Element (("example" | "programlisting" | "list" | "table" | "note"), _, _) :: _ -> ""
  | Element ("link", attributes, []) :: rest ->
    let target key = List.assoc_opt key attributes in
    let name = Option.value ~default:"" (target "id") in
    (if name = "" then "" else "`" ^ name ^ "`") ^ inline rest
  | Element (("link" | "emphasis" | "i" | "b" | "nobr"), _, children) :: rest ->
    inline children ^ inline rest
  | Element (_, _, []) :: rest -> inline rest
  | (Element _ as element) :: rest -> "`" ^ words (plain element) ^ "`" ^ inline rest
;;

(* the words that introduce what [inline] leaves out *)
let introduction =
  Re.Perl.compile_pat ~opts:[ `Caseless ] {|([,.]? (for|usage) example|[.] [^.]*)?:$|}
;;

let paragraph children =
  let quotes = Re.compile (Re.alt [ Re.str "\u{201c}"; Re.str "\u{201d}" ]) in
  Re.replace_string quotes ~by:"" (words (inline children))
  |> Re.replace_string introduction ~by:"."
;;

let read source path =
  let xml = Xmlm.make_input ~entity (`String (0, Source.read source path)) in
  let rec children acc =
    match Xmlm.input xml with
    | `El_end -> List.rev acc
    | `Data s -> children (Data s :: acc)
    | `El_start ((_, tag), attributes) ->
      let attributes = List.map (fun ((_, key), value) -> key, value) attributes in
      let nested = children [] in
      children (Element (tag, attributes, nested) :: acc)
    | `Dtd _ -> children acc
  in
  let directive name first nested =
    let last = fst (Xmlm.pos xml) in
    let find tag f =
      List.filter_map
        (function
          | Element (t, attributes, children) when t = tag -> Some (f attributes children)
          | _ -> None)
        nested
    in
    let contents children = words (String.concat "" (List.map plain children)) in
    let syntax attributes children =
      let block = List.assoc_opt "block" attributes = Some "yes" in
      let words = List.filter (( <> ) "") [ name; contents children ] in
      "`" ^ String.concat " " words ^ (if block then " { ... }" else ";") ^ "`"
    in
    let text =
      List.find_opt (( <> ) "") (find "para" (fun _ children -> paragraph children))
    in
    ( name
    , { path
      ; first
      ; last
      ; contexts = find "context" (fun _ children -> contents children)
      ; syntax = String.concat " or " (find "syntax" syntax)
      ; text = Option.value ~default:"" text
      } )
  in
  let rec scan depth acc =
    match Xmlm.input xml with
    | `El_start ((_, "directive"), attributes) ->
      let first = fst (Xmlm.pos xml) in
      let nested = children [] in
      (match List.assoc_opt ("", "name") attributes with
       | Some name -> scan depth (directive name first nested :: acc)
       | None -> Source.fail "Unnamed directive in %s" path)
    | `El_start _ -> scan (depth + 1) acc
    | `El_end when depth = 1 -> List.rev acc
    | `El_end -> scan (depth - 1) acc
    | `Data _ | `Dtd _ -> scan depth acc
  in
  try scan 0 [] with
  | Xmlm.Error ((line, _), error) ->
    Source.fail "%s:%d: %s" path line (Xmlm.error_message error)
;;

let folder = "xml/en/docs"

(* directives of one name can belong to several modules. The reference names them without
   [filter] and describes some modules together. No context means any context *)
let index source paths =
  let entries = List.concat_map (read source) paths in
  fun ~owner ~context name ->
    let family = List.nth (String.split_on_char '_' owner) 1 in
    let within part (key, e) = key = name && Filename.dirname e.path = folder ^ part in
    let named =
      [ within ("/" ^ family); within ""; (fun (key, _) -> key = name) ]
      |> List.find_map (fun known ->
        match List.filter known entries with
        | [] -> None
        | found -> Some found)
      |> Option.value ~default:[]
    in
    let own (_, e) =
      let filter = Re.compile (Re.str "_filter_") in
      Filename.basename e.path = Re.replace_string filter ~by:"_" owner ^ ".xml"
    in
    let candidates =
      match List.filter own named with
      | [] ->
        List.filter (fun (_, e) -> e.contexts = [] || List.mem context e.contexts) named
      | owned -> owned
    in
    match candidates with
    | [ (_, { path; first; last; syntax; text; _ }) ] ->
      let page = Filename.remove_extension (String.sub path 4 (String.length path - 4)) in
      Some
        { Schema.text = String.concat "\n\n" (List.filter (( <> ) "") [ syntax; text ])
        ; origin = Schema.origin ~last path first
        ; anchor = Printf.sprintf "https://nginx.org/%s.html#%s" page name
        ; relation = Direct
        }
    | _ -> None
;;
