open Polyglot
open Schema
open Printf
open Yojson.Safe.Util

let contains affix text = String.includes ~affix text

(* the first error in this text. What nginx opens or binds after it does not count *)
let judge text =
  Probe.with_file text (fun file ->
    let prefix = Filename.concat (Sys.getcwd ()) "prefix" in
    match Probe.run "nginx" [ "-t"; "-e"; "stderr"; "-p"; prefix; "-c"; file ] with
    | Ok _ -> None
    | Error (_, err) when contains "syntax is ok" err -> None
    | Error (_, err) ->
      let lines = String.split_on_char '\n' err in
      Some (Option.value ~default:err (List.find_opt (contains "[emerg]") lines)))
;;

(* the blocks around a statement of this scope, with what they need themselves *)
let enclose scope text =
  let opening = function
    | "http" :: _, "server" -> "server { listen 18080;"
    | "stream" :: _, "server" -> "server { listen 18081;"
    | "mail" :: _, "server" -> "server { listen 18082; protocol imap;"
    | _, "if" -> "if ($uri) {"
    | _, "location" -> "location / {"
    | _, "limit_except" -> "limit_except GET {"
    | _, "upstream" -> "upstream u { server 127.0.0.1:1;"
    | _, "mail" -> "mail { auth_http 127.0.0.1:1;"
    | _, name -> name ^ " {"
  in
  let path =
    match String.split_on_char '.' scope with
    | [ "main" ] -> []
    | "http" :: "location" :: rest -> "http" :: "server" :: "location" :: rest
    | path -> path
  in
  let nested =
    List.fold_right
      (fun name body -> opening (path, name) ^ "\n" ^ body ^ "\n}")
      path
      text
  in
  if scope = "events" then nested else "events {}\n" ^ nested
;;

(* the least and the greatest number of arguments of a directive without a block *)
let arguments (form : form) =
  List.fold_left
    (fun total (_, kind) ->
       let add least most =
         Option.map
           (fun (low, high) ->
              low + least, Option.bind high (fun high -> Option.map (( + ) high) most))
           total
       in
       match kind with
       | Block _ | Series { text = true; _ } -> None
       | Series { min; max; _ } -> add min max
       | Optional_arg _ -> add 0 (Some 1)
       | _ -> add 1 (Some 1))
    (Some (0, Some 0))
    form.args
;;

(* the claims of a form that nginx contradicts *)
let contradictions scope (form : form) text =
  let error text = judge (enclose scope text) |> Option.value ~default:"" in
  let unless valid message error =
    if valid
    then []
    else [ sprintf "%s.%s %s\n%s\n%s" scope form.name message text error ]
  in
  let twice = error (text ^ "\n" ^ text) in
  let once = form.cardinality = Optional in
  let duplicate = contains "duplicate" twice in
  let placed =
    [ "unknown directive"
    ; "not allowed here"
    ; "invalid number of arguments"
    ; "unexpected"
    ; "has no opening"
    ]
    |> List.for_all (fun message -> not (contains message twice))
  in
  let single =
    match form.args with
    (* nginx reads the value first, so another refusal can hide the duplicate *)
    | [ (_, Text _) ] -> twice <> ""
    | [ (_, (Boolean _ | Integer _ | Enum _ | Lexeme _)) ] -> duplicate
    (* one list can stand for several statements *)
    | _ -> true
  in
  let refuse n =
    let words = form.name :: List.init n (fun _ -> "x") in
    let error = error (String.concat " " words ^ ";") in
    unless
      (contains "invalid number of arguments" error)
      (sprintf "takes %d arguments" n)
      error
  in
  let counts =
    match arguments form with
    | None -> []
    | Some (least, most) ->
      (if least > 0 then refuse (least - 1) else [])
      @ Option.fold ~none:[] ~some:(fun most -> refuse (most + 1)) most
  in
  unless placed "is misplaced" twice
  @ unless (once || not (contains "is duplicate" twice)) "cannot be repeated" twice
  @ unless ((not once) || single) "can be repeated" twice
  @ counts
;;

(* every run of nginx stands alone, so the cores of the build share them *)
let parallel f xs =
  let cores = Option.bind (Sys.getenv_opt "NIX_BUILD_CORES") int_of_string_opt in
  let jobs = Option.fold ~none:1 ~some:(Int.max 1) cores in
  let share k () = List.concat_map f (List.filteri (fun i _ -> i mod jobs = k) xs) in
  List.init jobs (fun k -> Domain.spawn (share k)) |> List.concat_map Domain.join
;;

let () =
  let file = Sys.argv.(1) in
  let cases = Yojson.Safe.from_file Sys.argv.(2) in
  Probe.check_documents file cases;
  Sys.mkdir "prefix" 0o755;
  Sys.mkdir "prefix/logs" 0o755;
  let sample name = member name (member "documents" cases) in
  let names key = member key cases |> to_list |> List.map to_string in
  names "native"
  |> List.iter (fun name ->
    let text = sample name |> member "text" |> to_string in
    match judge text, member name (member "failures" cases) with
    | None, `Null -> ()
    | Some error, `String expected when contains expected error -> ()
    | error, _ ->
      failwith (sprintf "%s: %s" name (Option.value ~default:"no error" error)));
  let schema = Schema_json.decode (Yojson.Safe.from_file file) |> Result.get_ok in
  let statements name =
    let document = sample name |> member "document" in
    let scope = member "scope" document |> to_string in
    member "items" document
    |> to_list
    |> List.filter_map (fun item ->
      let one = `Assoc [ "scope", `String scope; "items", `List [ item ] ] in
      let document = Document.decode schema one |> Result.get_ok in
      let form = (List.hd document.items).form in
      if form.name = "statements"
      then None
      else Some (scope, form, Polyglot_native.Render.document document))
  in
  let judge (scope, form, text) = contradictions scope form text in
  match parallel judge (List.concat_map statements (names "statements")) with
  | [] -> ()
  | found -> failwith (String.concat "\n\n" found)
;;
