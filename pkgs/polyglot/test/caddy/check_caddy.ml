open Yojson.Safe.Util

let () =
  let schema = Sys.argv.(1) in
  let cases = Yojson.Safe.from_file Sys.argv.(2) in
  Probe.check_documents schema cases;
  member "documents" cases
  |> to_assoc
  |> List.iter (fun (name, sample) ->
    let text = member "text" sample |> to_string in
    Probe.with_file text (fun file ->
      let expected = member name (member "failures" cases) in
      match Probe.run "caddy" [ "adapt"; "--adapter"; "caddyfile"; "--config"; file ] with
      | Ok _ when expected <> `Null -> failwith ("expected native rejection for " ^ name)
      | Ok body ->
        let config = Yojson.Safe.from_string body in
        if member "apps" config = `Null then failwith ("missing apps for " ^ name);
        Yojson.Safe.to_file (name ^ ".json") config
      | Error (_, err)
        when expected <> `Null && String.includes ~affix:(to_string expected) err -> ()
      | Error (out, err) -> failwith (Printf.sprintf "%s: %s%s" name out err)))
;;
