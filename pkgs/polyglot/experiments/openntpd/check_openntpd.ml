open Polyglot
open Openntpd

let document value =
  let item = `Assoc [ "form", `String "root.file"; "args", `Assoc [ "value", value ] ] in
  `Assoc [ "scope", `String "root"; "items", `List [ item ] ]
;;

(* accepted files must exercise each retained alternative in its own nonterminal *)
let check_coverage (g : Schema.grammar) =
  let seen = Hashtbl.create 32 in
  let slot key =
    match List.assoc_opt key g.tokens with
    | Some (Schema.Fixed _) -> false
    | _ -> true
  in
  let rec visit key = function
    | `String _ -> ()
    | `Assoc [ (tag, `List children) ] ->
      let branches = List.assoc key g.rules in
      let p = List.find (fun (p : Schema.production) -> p.tag = tag) branches in
      Hashtbl.replace seen (key, tag) ();
      List.iter2 visit (List.filter slot p.symbols) children
    | _ -> failwith "invalid sample"
  in
  List.iter (visit "grammar") Samples.accepted;
  List.iter
    (fun (lhs, alternatives) ->
       List.iter
         (fun (p : Schema.production) ->
            if not (Hashtbl.mem seen (lhs, p.tag))
            then Source.fail "missing sample for %s -> %s" lhs p.tag)
         alternatives)
    g.rules
;;

let () =
  let schema = read Sys.argv.(1) |> Schema_json.encode |> Schema_json.decode |> ok in
  let data = Schema.data schema in
  assert (
    List.map (fun (e : Schema.exclusion) -> e.name) data.excluded
    = [ "grammar -> grammar error '\\n'" ]);
  let write (name, value) =
    Out_channel.with_open_bin
      (Filename.concat Sys.argv.(2) name)
      (fun ch -> output_string ch value)
  in
  let plan = Polyglot_nix.Plan.make schema |> ok in
  List.iter write (Polyglot_nix.Emit.files plan schema);
  let sample tree =
    let doc = document tree in
    let text = Document.decode schema doc |> ok |> Polyglot_native.Render.document in
    `Assoc [ "tree", tree; "document", doc; "text", `String text ]
  in
  List.iter
    (fun tree -> assert (Result.is_error (Document.decode schema (document tree))))
    Samples.invalid;
  let rows =
    `Assoc
      [ "accepted", `List (List.map sample Samples.accepted)
      ; "deferred", `List (List.map sample Samples.deferred)
      ; "invalid", `List Samples.invalid
      ]
  in
  check_coverage (Option.get data.grammar);
  write ("cases.json", Json.encode rows)
;;
