open Polyglot_extracted
open Table

let bind commands =
  let config = "options {\n" ^ String.concat "\n" commands ^ "\n};\n" in
  Probe.with_file config (fun file ->
    match Probe.run "named-checkconf" [ "-p"; file ] with
    | Ok output -> Ok output
    | Error (out, err) ->
      let msg = out ^ err in
      if String.includes ~affix:"'recursion' redefined" msg
      then Error ()
      else failwith msg)
;;

let caddy ~route commands =
  let body = String.concat "\n" commands in
  let body = if route then "route {\n" ^ body ^ "\n}" else body in
  let config = "http://example.test {\n" ^ body ^ "\n}\n" in
  Probe.with_file config (fun file ->
    (* a path argument would become a different file_server hide entry in every run *)
    In_channel.with_open_bin file (fun input ->
      let stdin = Unix.descr_of_in_channel input in
      match
        Probe.run ~stdin "caddy" [ "adapt"; "--adapter"; "caddyfile"; "--config"; "-" ]
      with
      | Ok out -> Ok Yojson.Safe.(from_string out |> sort |> to_string)
      | Error (out, err) -> failwith (out ^ err)))
;;

let rec words alphabet = function
  | 0 -> [ [] ]
  | n ->
    let suffixes = words alphabet (n - 1) in
    List.concat_map (fun a -> List.map (List.cons a) suffixes) alphabet
;;

let bound = 3

(* the prefix tree models only the measured words. Longer words share an
   overflow state so they cannot support a claim about native behavior *)
let certify alphabet project outputs =
  let letters = List.map fst alphabet in
  let states = List.mapi (fun i xs -> xs, i) ([] :: List.map fst outputs) in
  let overflow = List.length states in
  let labels =
    outputs |> List.map snd |> List.sort_uniq compare |> List.mapi (fun i v -> v, i + 1)
  in
  let rows =
    List.map
      (fun (xs, i) ->
         let label = if i = 0 then 0 else List.assoc (List.assoc xs outputs) labels in
         let step a =
           if List.length xs = bound then overflow else List.assoc (xs @ [ a ]) states
         in
         label, List.map step letters)
      states
  in
  let m =
    machine
      ~blocks:(List.map snd alphabet)
      (rows @ [ overflow, List.map (fun _ -> overflow) letters ])
  in
  let related =
    List.concat_map
      (fun (xs, i) ->
         List.filter_map
           (fun (ys, j) -> if project xs = project ys then Some (nat i, nat j) else None)
           states)
      states
  in
  let cert =
    Observer.
      { reachable = List.init (overflow + 1) nat
      ; related = (nat overflow, nat overflow) :: related
      }
  in
  (* check each table label against the measured outcome, including both
     sides of a counterexample. Certificate rejection alone proves nothing *)
  let indices = List.mapi (fun i s -> s, nat i) letters in
  List.iter
    (fun (xs, expected) ->
       let word = List.map (fun s -> List.assoc s indices) xs in
       match Observer.observe m word with
       | Some label when int label = List.assoc expected labels -> ()
       | _ -> failwith "mismatched observation")
    outputs;
  Observer.check m cert
;;

let experiment name alphabet observer ~groups ~collisions ~rejections =
  let letters = List.map fst alphabet in
  let project = Grouping.group (fun a -> List.assoc a alphabet) in
  let samples = List.concat_map (words letters) (List.init bound succ) in
  let outputs = List.map (fun xs -> xs, observer xs) samples in
  let rejected = List.filter (fun (_, output) -> Result.is_error output) outputs in
  let conflicts =
    List.filter (fun (xs, v) -> List.assoc (project xs) outputs <> v) outputs
  in
  let count rows =
    List.map (fun (xs, _) -> project xs) rows |> List.sort_uniq compare |> List.length
  in
  let actual = count outputs, count conflicts, List.length rejected in
  let n, k, r = actual in
  Printf.printf
    "%s: %d samples, %d rejections, %d/%d groups differ\n%!"
    name
    (List.length samples)
    r
    k
    n;
  if actual <> (groups, collisions, rejections)
  then failwith ("unexpected observations for " ^ name);
  if certify alphabet project outputs <> (conflicts = [])
  then failwith ("unexpected certificate for " ^ name);
  match conflicts with
  | [] -> ()
  | (xs, _) :: _ ->
    Printf.printf
      "witness [%s] vs [%s]\n"
      (String.concat ", " xs)
      (String.concat ", " (project xs))
;;

let () =
  let options =
    [ "check-names response warn;", true
    ; "check-names response fail;", true
    ; "recursion no;", false
    ]
  in
  let http =
    [ "redir https://redirect.test{uri}", true; "file_server /asset.html", false ]
  in
  experiment "BIND options" options bind ~groups:25 ~collisions:0 ~rejections:8;
  experiment "Caddy site" http (caddy ~route:false) ~groups:9 ~collisions:0 ~rejections:0;
  experiment "Caddy route" http (caddy ~route:true) ~groups:9 ~collisions:3 ~rejections:0
;;
