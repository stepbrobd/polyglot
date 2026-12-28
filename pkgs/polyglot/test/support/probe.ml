open Printf

let temporary f =
  let path = Filename.temp_file "polyglot" ".tmp" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)
;;

let with_file content f =
  temporary (fun path ->
    Out_channel.with_open_bin path (fun oc -> output_string oc content);
    f path)
;;

(* BIND writes diagnostics to stdout, polyglot writes them to stderr *)
let run ?(stdin = Unix.stdin) tool args =
  let capture f =
    temporary (fun path ->
      let result =
        Out_channel.with_open_bin path (fun oc -> f (Unix.descr_of_out_channel oc))
      in
      result, In_channel.with_open_bin path In_channel.input_all)
  in
  let wait stdout stderr =
    let pid =
      Unix.create_process tool (Array.of_list (tool :: args)) stdin stdout stderr
    in
    snd (Unix.waitpid [] pid)
  in
  let (status, err), out = capture (fun stdout -> capture (wait stdout)) in
  match status with
  | Unix.WEXITED 0 -> Ok out
  | Unix.WEXITED 1 -> Error (out, err)
  | _ -> failwith (sprintf "%s terminated abnormally\n%s%s" tool out err)
;;

let render schema values =
  with_file (Yojson.Safe.to_string values) (fun path ->
    run "polyglot" [ "render"; "--schema"; schema; "--values"; path ])
;;

(* Each Nix document must be consumable by the CLI without any target state. *)
let check_documents schema cases =
  let open Yojson.Safe.Util in
  member "documents" cases
  |> to_assoc
  |> List.iter (fun (name, sample) ->
    let doc = member "document" sample in
    let text = member "text" sample |> to_string in
    match render schema doc with
    | Ok output
      when output
           = if text = "" || String.ends_with ~suffix:"\n" text then text else text ^ "\n"
      -> ()
    | Ok output -> failwith (sprintf "%s rendered differently\n%s\n%s" name output text)
    | Error (out, err) -> failwith (sprintf "%s did not reload\n%s%s" name out err))
;;
