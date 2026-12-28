module Report = Polyglot_bison.Report

let read path =
  match Report.read path with
  | Error message -> failwith message
  | Ok report -> Array.of_list report.productions
;;

let document (rules : Report.production array) trace =
  (* one stack entry per parser symbol, including punctuation and midrule actions *)
  let stack = Stack.create () in
  let entries = ref [] in
  let reduce i =
    let p = rules.(i) in
    let args =
      List.fold_left
        (fun acc _ ->
           match Stack.pop stack with
           | `Null -> acc
           | arg -> arg :: acc)
        []
        p.rhs
    in
    if Report.is_action p.lhs
    then `Null
    else (
      let symbol name = if Report.is_action name then "$@" else name in
      let prec =
        match p.precedence with
        | None -> []
        | Some token -> [ "%prec"; token ]
      in
      let tag = String.concat " " (List.map symbol p.rhs @ prec) in
      let tree = `Assoc [ tag, `List args ] in
      if p.lhs = "conf" then entries := tree :: !entries;
      tree)
  in
  trace
  |> String.split_on_char '\n'
  |> List.iter (function
    | "" -> ()
    | "s" -> Stack.push `Null stack
    | line ->
      let value = String.sub line 1 (String.length line - 1) in
      (match line.[0] with
       | 's' -> Stack.push (`String value) stack
       | 'r' -> Stack.push (reduce (int_of_string value)) stack
       | _ -> failwith ("Unexpected BIRD trace event " ^ line)));
  if Stack.length stack <> 1 || !entries = [] then failwith "Incomplete BIRD parse";
  let item tree =
    `Assoc [ "form", `String "root.declarations"; "args", `Assoc [ "value", tree ] ]
  in
  `Assoc [ "scope", `String "root"; "items", `List (List.rev_map item !entries) ]
;;

let trace path =
  match Probe.run "bird-observe" [ path; "--trace" ] with
  | Ok out -> out
  | Error (_, err) -> failwith ("BIRD trace failed for " ^ path ^ "\n" ^ err)
;;

let check schema =
  let rules = read "obj/conf/cf-parse.xml" in
  List.iter
    (fun path ->
       let original = trace path in
       match Probe.render schema (document rules original) with
       | Error (_, err) -> failwith ("Cannot render " ^ path ^ "\n" ^ err)
       | Ok output ->
         Probe.with_file output (fun file ->
           if trace file <> original then failwith ("BIRD parse changed for " ^ path)))
    [ "bird.conf"
    ; "doc/bird.conf.example"
    ; "doc/bird.conf.example2"
    ; "filter/test.conf2"
    ; "filter/test.conf.overlay"
    ; "proto/aggregator/test.conf"
    ]
;;
