open Polyglot

(* only the leading paragraph of an mdoc directive item *)
let lookup manual words =
  let header = Re.Perl.compile_pat {|^\.It (?:Xo )?Ic ([a-z ]+) Ar |} in
  let body = function
    | ".Xr ntpd 8" -> Some "ntpd(8)"
    | ".Sq *" -> Some "`*`"
    | "For example:" -> None
    | line ->
      (match String.split_on_char ' ' line with
       | (".Cm" | ".Ic") :: name ->
         let name, suffix =
           match List.rev name with
           | "," :: rest -> List.rev rest, ","
           | _ -> name, ""
         in
         Some ("`" ^ String.concat " " name ^ "`" ^ suffix)
       | _ when String.starts_with ~prefix:"." line -> None
       | _ -> Some line)
  in
  let find (path, text) =
    let lines = String.split_on_char '\n' text in
    let matches s =
      match Re.exec_opt header s with
      | Some m -> Re.Group.get m 1 = String.concat " " words
      | None -> false
    in
    match List.filter_mapi (fun n s -> if matches s then Some n else None) lines with
    | [ i ] ->
      let tail =
        List.drop (i + 1) lines
        |> List.drop_while (fun s -> s = ".Xc" || String.starts_with ~prefix:".Op " s)
      in
      let paragraph =
        List.map body tail |> List.take_while Option.is_some |> List.filter_map Fun.id
      in
      let text = String.concat " " paragraph in
      if not (String.ends_with ~suffix:"." text)
      then None
      else (
        let last = List.length lines - List.length tail + List.length paragraph in
        let origin = Schema.origin ~last path (i + 1) in
        let anchor = "https://man.openbsd.org/ntpd.conf.5#" ^ List.hd words in
        Some { Schema.text; origin; anchor; relation = Direct })
    | _ -> None
  in
  Option.bind manual find
;;
