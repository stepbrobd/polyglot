open Printf
open Yojson.Safe.Util

let field ?(missing = "-") peer key =
  let fact = member key peer in
  match member "state" fact |> to_string with
  | "absent" -> missing
  | "known" ->
    (match member "value" fact with
     | `String s -> s
     | `Int n -> string_of_int n
     | `Bool b -> string_of_bool b
     | _ -> failwith ("invalid scalar " ^ key))
  | _ -> failwith ("unknown field " ^ key)
;;

(* the probe walks BIRD's entire protocol list, including disabled peers *)
let observation report names =
  let observe name =
    let peers = member "bgp" (member "protocol" report) in
    let peer = member "parsed" (member name peers) in
    let local = member "local" peer
    and remote = member "neighbor" peer in
    String.concat
      " "
      [ name
      ; field peer "disabled"
      ; field local "address"
      ; field local "as"
      ; field local "port"
      ; field remote "address"
      ; field ~missing:"0" remote "as"
      ; field remote "port"
      ; field remote "peer-type"
      ; field peer "hold-time"
      ; field peer "multihop"
      ; field peer "connect-delay-time"
      ]
  in
  names |> List.map (fun v -> observe (to_string v)) |> String.concat "\n"
;;

let check schema renders =
  let resolve document =
    Probe.with_file (Yojson.Safe.to_string document) (fun path ->
      Probe.run "polyglot" [ "resolve"; "--schema"; schema; "--values"; path ])
  in
  member "queries" renders
  |> to_assoc
  |> List.iter (fun (name, sample) ->
    let report = member "resolved" sample in
    let document = member "document" sample in
    (match resolve document with
     | Error (out, err) -> failwith (sprintf "%s resolution failed\n%s%s" name out err)
     | Ok out ->
       if not (Yojson.Safe.equal report (Yojson.Safe.from_string out))
       then
         failwith
           (sprintf
              "%s queries disagree\n%s\n%s"
              name
              out
              (Yojson.Safe.pretty_to_string report)));
    let membership = member "membership" report in
    if name = "openFile" || name = "borrowed"
    then (
      if member "state" membership <> `String "unknown"
      then failwith "include closed the peer set")
    else (
      let expected =
        if name = "mixed"
        then "transit4 false - 64512 179 192.0.2.11 64513 179 - 40 64 5"
        else observation report (member "value" membership |> to_list)
      in
      let config = member "text" sample |> to_string in
      Probe.with_file (config ^ "\n") (fun path ->
        match Probe.run "bird-observe" [ path ] with
        | Ok out when String.trim out = expected -> ()
        | Ok out ->
          failwith
            (sprintf "%s BIRD stored\n%s\nExpected\n%s\n%s" name out expected config)
        | Error (out, err) ->
          failwith (sprintf "%s BIRD query failed\n%s%s\n%s" name out err config))))
;;
