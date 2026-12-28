open Polyglot

let path = "doc/bird.sgml"
let source_url version = "https://gitlab.nic.cz/labs/bird/-/blob/v" ^ version

type label = string * (string * int)

type t =
  { version : string
  ; lines : (int * string) list
  ; labels : label list
  ; globals : label list
  ; tables : label list
  ; common : label list
  ; shared : label list
  ; channel : label list
  }

let parse ~version text =
  let lines =
    String.split_on_char '\n' text |> List.mapi (fun n line -> n + 1, String.trim line)
  in
  (* protocol and channel sections can share a directive spelling *)
  let tag =
    Re.Perl.compile_pat {|^<tag><label id="([^"]+)">([a-z0-9_]+(?: [a-z0-9_]+)*) |}
  in
  let section id =
    let label = Printf.sprintf {|<label id="%s">|} id in
    lines
    |> List.drop_while (fun (_, s) -> s <> label)
    |> List.drop 1
    |> List.take_while (fun (_, s) ->
      not
        (String.starts_with ~prefix:"<sect" s || String.starts_with ~prefix:"<label id=" s))
    |> List.filter_map (fun (line, s) ->
      Option.map (fun m -> Re.Group.get m 2, (Re.Group.get m 1, line)) (Re.exec_opt tag s))
  in
  { version
  ; lines
  ; labels = section "bgp-proto-config"
  ; globals = section "global-opts"
  ; tables = section "rtable-opts"
  ; common = section "channel-opts"
  ; shared = section "protocol-opts"
  ; channel = section "bgp-channel-config"
  }
;;

let read ~version source = parse ~version (Source.read source path)

let plain text =
  let replace re f = Re.replace (Re.Perl.compile_pat re) ~f in
  let content groups = Re.Group.get groups 1 in
  text
  |> Re.replace_string (Re.Perl.compile_pat "</?(p|cf)>") ~by:""
  |> Re.replace_string (Re.Perl.compile_pat "&nbsp;") ~by:" "
  |> replace {|<m/([^/]+)/|} content
  |> replace {|<(?:cf|it|em)/([^/]+)/|} content
  |> replace {|<ref id="[^"]+" name="([^"]+)">|} content
  |> replace {|<rfc id="([0-9]+)">|} (fun m -> "RFC " ^ content m)
;;

let lookup ?at ?paragraph ?(whole = false) { version; lines; _ } anchor =
  let label = Re.compile (Re.str (Printf.sprintf {|<label id="%s">|} anchor)) in
  let matches = List.filter (fun (_, line) -> Re.execp label line) lines in
  let first, link =
    match at, matches with
    | Some line, _ :: _ :: _ when List.mem_assoc line matches ->
      (* SGML labels shared by two sections have no unique HTML target *)
      line, Printf.sprintf "%s/%s#L%d" (source_url version) path line
    | _ ->
      let first, _ = Build.unique ("manual label " ^ anchor) matches in
      first, Printf.sprintf "https://bird.nic.cz/doc/bird-%s.html#%s" version anchor
  in
  let count =
    if List.mem anchor [ "device"; "bgp-passive"; "bgp-channel-config" ] then 2 else 1
  in
  let rec excerpt parts = function
    | [] | (_, "") :: _ -> Source.fail "missing BIRD manual text for %s" anchor
    | (last, line) :: rest ->
      let parts = line :: parts in
      let text = String.concat " " (List.rev parts) in
      let stops = Re.all (Re.Perl.compile_pat {|\.($| )|}) text in
      let stops =
        List.filter
          (fun m ->
             let i = Re.Group.start m 0 in
             i < 3 || not (List.mem (String.sub text (i - 3) 3) [ "e.g"; "i.e" ]))
          stops
      in
      (match List.nth_opt stops (count - 1) with
       | None -> excerpt parts rest
       | Some marker ->
         let text = String.sub text 0 (Re.Group.start marker 0 + 1) |> plain in
         let relation =
           match anchor with
           | "bgp" | "device" | "bgp-channel-config" -> Schema.Enclosing
           | _ -> Direct
         in
         { Schema.text; anchor = link; relation; origin = Schema.origin path first ~last })
  in
  let body = lines |> List.drop first |> List.drop_while (fun (_, line) -> line = "") in
  let first, body =
    match paragraph with
    | None -> first, body
    | Some phrase ->
      let section =
        List.take_while (fun (_, s) -> not (String.starts_with ~prefix:"<sect" s)) body
      in
      let line, _ =
        List.filter
          (fun (_, s) ->
             String.starts_with ~prefix:"<p>" s && String.includes ~affix:phrase s)
          section
        |> Build.unique ("manual paragraph in " ^ anchor)
      in
      ( line
      , List.drop_while (fun (n, _) -> n < line) section
        |> List.take_while (fun (_, s) -> s <> "") )
  in
  if not whole
  then excerpt [] body
  else (
    let paragraph (_, line) =
      not
        (List.exists
           (fun prefix -> String.starts_with ~prefix line)
           [ "<tag>"; "</descrip>"; "<sect"; "<label " ])
    in
    let parts =
      List.take_while paragraph body |> List.rev |> List.drop_while (fun (_, s) -> s = "")
    in
    match parts with
    | [] -> Source.fail "missing BIRD manual text for %s" anchor
    | (last, _) :: _ ->
      let text =
        List.rev_map
          (fun (_, line) ->
             Re.replace_string (Re.Perl.compile_pat {|[ \t]+|}) ~by:" " line)
          parts
        |> String.concat " "
        |> Re.replace_string (Re.Perl.compile_pat "  +") ~by:"\n\n"
        |> plain
      in
      { Schema.text
      ; anchor = link
      ; relation = Direct
      ; origin = Schema.origin path first ~last
      })
;;

let protocol manual word =
  let anchor = if word = "kernel" then "krt" else word in
  let labels = List.map snd manual.lines in
  let present id = List.mem (Printf.sprintf {|<label id="%s">|} id) labels in
  let intro = List.find_opt present [ anchor ^ "-intro"; anchor ^ "-introduction" ] in
  let doc = lookup manual (Option.value ~default:anchor intro) in
  { doc with relation = Schema.Enclosing }
;;

let entry ?whole manual labels words =
  match
    List.filter_map (fun (title, id) -> if title = words then Some id else None) labels
  with
  | [] -> None
  | ids ->
    let id, at = Build.unique ("manual entry for " ^ words) ids in
    Some (lookup ~at ?whole manual id)
;;

let global manual words ~active =
  let paragraph id phrase = Some (lookup ~paragraph:phrase ~whole:true manual id) in
  match words with
  | "cli" -> paragraph "remote-control-configuration" "additional remote control sockets"
  | "threads" when active -> paragraph "global-thread-setup" "thread group setting"
  | _ -> entry ~whole:true manual manual.globals words
;;

let option manual lhs words =
  let labels =
    match lhs with
    | "table_opt" -> manual.tables
    | "bgp_channel_item" -> manual.channel
    | _ -> manual.common
  in
  match lhs, words with
  | "channel_item_", ("import" | "export") ->
    Some (lookup ~whole:true manual ("proto-" ^ words))
  | _ -> entry ~whole:true manual labels words
;;

(* one entry can describe several alternatives of a setting *)
let rec shared manual words =
  match entry ~whole:true manual manual.shared (String.concat " " words) with
  | None when List.compare_length_with words 1 > 0 ->
    shared manual (List.take (List.length words - 1) words)
  | doc -> doc
;;

let bgp manual words =
  match entry manual manual.labels words with
  | None when List.mem words [ "hold time"; "passive" ] ->
    Source.fail "missing BIRD manual entry for %s" words
  | None -> lookup manual "bgp"
  | Some doc -> doc
;;
