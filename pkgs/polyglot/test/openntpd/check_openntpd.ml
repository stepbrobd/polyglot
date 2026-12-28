open Polyglot
open Yojson.Safe.Util

let ok = function
  | Ok x -> x
  | Error msg -> failwith msg
;;

let () =
  let path = Sys.argv.(1) in
  let cases = Yojson.Safe.from_file Sys.argv.(2) in
  let schema = Json.read path |> ok |> Schema_json.decode |> ok in
  let grammar = Option.get (Schema.data schema).grammar in
  Probe.check_documents path cases;
  member "invalid" cases
  |> to_list
  |> List.iter (fun doc ->
    if Result.is_ok (Probe.render path doc)
    then failwith "accepted an invalid grammar tree");
  let seen = Hashtbl.create 32 in
  let rec visit key tree =
    let tag, children =
      match to_assoc tree with
      | [ (tag, `List children) ] -> tag, children
      | _ -> failwith "invalid sample"
    in
    let alternatives = List.assoc key grammar.rules in
    let p = List.find (fun (p : Schema.production) -> p.tag = tag) alternatives in
    Hashtbl.replace seen (key, tag) ();
    let remaining children name =
      match List.assoc_opt name grammar.tokens, children with
      | Some (Schema.Fixed _), _ -> children
      | Some _, _ :: rest -> rest
      | None, child :: rest ->
        visit name child;
        rest
      | _ -> failwith "missing sample child"
    in
    assert (List.fold_left remaining children p.symbols = [])
  in
  member "documents" cases
  |> to_assoc
  |> List.iter (fun (name, sample) ->
    if String.starts_with ~prefix:"file" name
    then
      member "document" sample
      |> member "items"
      |> to_list
      |> List.hd
      |> member "args"
      |> member "value"
      |> visit "grammar");
  List.iter
    (fun (lhs, alternatives) ->
       List.iter
         (fun (p : Schema.production) ->
            if not (Hashtbl.mem seen (lhs, p.tag))
            then Source.fail "missing sample for %s -> %s" lhs p.tag)
         alternatives)
    grammar.rules
;;
