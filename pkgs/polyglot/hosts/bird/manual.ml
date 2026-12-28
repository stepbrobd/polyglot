open Polyglot

let path = "doc/bird.sgml"

type t =
  { version : string
  ; lines : (int * string) list
  ; labels : (string * string) list
  }

let parse ~version text =
  let lines =
    String.split_on_char '\n' text |> List.mapi (fun n line -> n + 1, String.trim line)
  in
  (* protocol and channel sections can share a directive spelling *)
  let tag =
    Re.Perl.compile_pat {|^<tag><label id="(bgp-[^"]+)">([a-z0-9_]+(?: [a-z0-9_]+)*) |}
  in
  let labels =
    lines
    |> List.drop_while (fun (_, s) -> s <> {|<label id="bgp-proto-config">|})
    |> List.take_while (fun (_, s) -> s <> {|<label id="bgp-channel-config">|})
    |> List.filter_map (fun (_, s) ->
      Option.map (fun m -> Re.Group.get m 2, Re.Group.get m 1) (Re.exec_opt tag s))
  in
  { version; lines; labels }
;;

let read ~version source = parse ~version (Source.read source path)

let plain text =
  let replace re f = Re.replace (Re.Perl.compile_pat re) ~f in
  let content groups = Re.Group.get groups 1 in
  text
  |> Re.replace_string (Re.Perl.compile_pat "</?(p|cf)>") ~by:""
  |> replace {|<cf/([^/]+)/|} content
  |> replace {|<ref id="[^"]+" name="([^"]+)">|} content
  |> replace {|<rfc id="([0-9]+)">|} (fun m -> "RFC " ^ content m)
;;

let lookup { version; lines; _ } anchor =
  let label = Re.compile (Re.str (Printf.sprintf {|<label id="%s">|} anchor)) in
  let matches = List.filter (fun (_, line) -> Re.execp label line) lines in
  let first, _ = Build.unique ("manual label " ^ anchor) matches in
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
         let anchor =
           Printf.sprintf "https://bird.nic.cz/doc/bird-%s.html#%s" version anchor
         in
         { Schema.text; anchor; relation; origin = Schema.origin path first ~last })
  in
  lines |> List.drop first |> List.drop_while (fun (_, line) -> line = "") |> excerpt []
;;

let protocol manual word =
  let anchor = if word = "kernel" then "krt" else word in
  let labels = List.map snd manual.lines in
  let present id = List.mem (Printf.sprintf {|<label id="%s">|} id) labels in
  let intro = List.find_opt present [ anchor ^ "-intro"; anchor ^ "-introduction" ] in
  let doc = lookup manual (Option.value ~default:anchor intro) in
  { doc with relation = Schema.Enclosing }
;;

let bgp manual words =
  let labels =
    List.filter_map
      (fun (title, id) -> if title = words then Some id else None)
      manual.labels
  in
  match labels with
  | [] when List.mem words [ "hold time"; "passive" ] ->
    Source.fail "missing BIRD manual entry for %s" words
  | [] -> lookup manual "bgp"
  | _ -> lookup manual (Build.unique ("manual entry for " ^ words) labels)
;;
