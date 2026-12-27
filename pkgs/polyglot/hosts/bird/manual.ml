open Polyglot

let path = "doc/bird.sgml"

let read source =
  Source.read source path
  |> String.split_on_char '\n'
  |> List.mapi (fun n line -> n + 1, String.trim line)
;;

let lookup ~version lines anchor =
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
      (match List.nth_opt (Re.all (Re.compile (Re.char '.')) text) (count - 1) with
       | None -> excerpt parts rest
       | Some marker ->
         let text = String.sub text 0 (Re.Group.stop marker 0) in
         let text = Re.replace_string (Re.Perl.compile_pat "</?(p|cf)>") ~by:"" text in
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
