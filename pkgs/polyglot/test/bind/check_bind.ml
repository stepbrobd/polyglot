open Printf
open Fixtures
open Probe

(* reject unrecognized syntax instead of dropping observations *)
let decode scope output =
  let malformed () = failwith ("unexpected named-checkconf output\n" ^ output) in
  let clause line =
    match String.split_on_char ';' line with
    | [ words; "" ] ->
      (match String.split_on_char ' ' words with
       | [ "port"; port ] -> Port (int_of_string port)
       | [ "recursion"; "yes" ] -> Recursion true
       | [ "recursion"; "no" ] -> Recursion false
       | [ "check-mx"; policy ] -> Check_mx policy
       | [ "disable-empty-zone"; word ] -> Empty_zone (Scanf.sscanf word "%S%!" Fun.id)
       | [ "check-names"; kind; policy ] -> Names (kind, policy)
       | [ "check-names"; policy ] -> Zone_names policy
       | _ -> malformed ())
    | _ -> malformed ()
  in
  let lines = String.trim output |> String.split_on_char '\n' |> List.map String.trim in
  match scope, lines with
  | Options, "options {" :: rest ->
    (match List.rev rest with
     | "};" :: clauses -> List.rev_map clause clauses
     | _ -> malformed ())
  | ( Primary_zone
    , [ "zone \"example.test\" {"
      ; "type primary;"
      ; line
      ; "file \"db.example.test\";"
      ; "};"
      ] ) -> [ clause line ]
  | _ -> malformed ()
;;

let observe scope fragment =
  let config =
    match scope with
    | Options -> sprintf "options {\n%s\n};\n" fragment
    | Primary_zone ->
      sprintf
        "zone \"example.test\" { type primary; file \"db.example.test\";\n%s\n};\n"
        fragment
  in
  with_file config (fun path ->
    match run "named-checkconf" [ "-p"; path ] with
    | Ok output -> Ok (decode scope output)
    | Error (out, err) -> Error (out ^ err))
;;

let agrees expected observed =
  match expected, observed with
  | Ok wanted, Ok actual -> wanted = actual
  | Error reason, Error text -> String.includes ~affix:reason text
  | _ -> false
;;

let check source case fragment =
  let observed = observe case.scope fragment in
  let describe = function
    | Ok clauses -> body clauses
    | Error text -> "rejection " ^ text
  in
  if not (agrees case.expected observed)
  then
    failwith
      (sprintf
         "%s in %s\n%s\nexpected %s\nobserved %s"
         source
         (scope_id case.scope)
         fragment
         (describe case.expected)
         (describe observed))
;;

(* both mutants must pass validation and differ from the requested sequence *)
let check_mutation input =
  let observed = observe Options (body input) in
  if observed <> Ok input || agrees response.expected observed
  then failwith ("expected a distinct accepted configuration\n" ^ body input)
;;

let check_invalid schema (scope, input) =
  match render schema (values scope input) with
  | Error ("", diagnostic) when String.trim diagnostic <> "" -> ()
  | Error (out, err) ->
    failwith
      (sprintf
         "expected only a diagnostic on stderr for\n%s\nreceived %S and %S"
         (body input)
         out
         err)
  | Ok _ ->
    failwith
      (sprintf "render accepted invalid %s input\n%s" (scope_id scope) (body input))
;;

(* the native printer regroups clauses and cannot check our presentation order *)
let check_render source case text =
  check source case text;
  let expected = body case.input in
  if String.trim text <> expected
  then failwith (sprintf "%s fragment\nexpected %s\nreceived %s" source expected text)
;;

let () =
  let schema, file =
    match Sys.argv with
    | [| _; schema; file |] -> schema, file
    | _ -> failwith "usage: check_bind SCHEMA RENDERS_JSON"
  in
  List.iter (fun case -> check "probe" case (body case.input)) (globals @ scopes);
  List.iter check_mutation mutations;
  let nix = Yojson.Safe.from_file file in
  List.iter
    (fun (name, case) ->
       let cli =
         match render schema (values case.scope case.input) with
         | Ok output -> output
         | Error (out, err) ->
           failwith (sprintf "polyglot render failed for %s\n%s%s" name out err)
       in
       check_render ("polyglot " ^ name) case cli;
       check_render ("Nix " ^ name) case Yojson.Safe.Util.(member name nix |> to_string))
    renders;
  List.iter (check_invalid schema) invalid;
  printf
    "BIND passed %d global and %d scope probes, %d mutations, %d cases per emitter and \
     %d invalid CLI inputs\n"
    (List.length globals)
    (List.length scopes)
    (List.length mutations)
    (List.length renders)
    (List.length invalid)
;;
