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

let check_documents schema nix =
  let get k = Yojson.Safe.Util.(member k nix |> to_string) in
  let file = get "file" in
  let native args config =
    with_file config (fun path ->
      match run "named-checkconf" [ args; path ] with
      | Ok output -> output
      | Error (out, err) -> failwith (out ^ err))
  in
  let documents = Yojson.Safe.Util.member "documents" nix in
  let products =
    {|
remote-servers "192.0.2.1" { 192.0.2.2; };
zone "policy.test" {
  type primary;
  file "db";
  update-policy { grant client. zonesub A(2) AAAA; deny client. self .; };
};
zone "catalog.test" { type secondary; primaries { "192.0.2.1"; 192.0.2.1 port 5353; }; };
options {
  catalog-zones { zone catalog.test in-memory yes default-masters { 192.0.2.3; }; };
  response-policy { zone policy.test nsip-enable 1 policy cname alias.test.; } nsip-enable 0;
  dnstap { client response; };
  dnstap-output file "tap" versions 2 size 1m;
  rrset-order { type AAAA order cyclic; };
};
logging { channel example { file "test.log" suffix increment size default versions 2; severity debug 3; }; };
dnssec-policy example { keys { csk key-directory lifetime P365D algorithm RSASHA256 tag-range 100 65000 2048; }; };
|}
  in
  let check_document (name, sample) =
    let text = Yojson.Safe.Util.(member "text" sample |> to_string) in
    with_file text (fun path ->
      match run "named-checkconf" [ "-c"; "-p"; "-x"; path ] with
      | Ok _ when name = "unix" -> failwith "named-checkconf accepted a Unix control"
      | Error (out, err)
        when name = "unix"
             && String.includes
                  ~affix:"unix control 'test.example': not supported"
                  (out ^ err) -> ()
      | Ok output ->
        let expect =
          List.iter (fun affix ->
            if not (String.includes ~affix output)
            then failwith (name ^ " lost " ^ affix ^ "\n" ^ output))
        in
        if name = "compact"
        then
          expect
            [ "10.0.0.0/8;"
            ; "172.16.0.0/12;"
            ; "192.168.0.0/16;"
            ; "192.0.2.0/24;"
            ; "10.0.0.0/20;"
            ; "server 172.16.0.0/12 {"
            ];
        if name = "products" && output <> native "-p" products
        then failwith ("nested tuple values differ\n" ^ output);
        if name = "cases"
        then (
          expect
            [ "fetch-quota-params 100 0.50 1.00 0.55;"
            ; "query-source none;"
            ; {|grant "client." zonesub ;|}
            ; {|grant "client." wildcard "*.rules.test." ;|}
            ];
          let channels =
            String.split_on_char '\n' output
            |> List.filter (String.starts_with ~prefix:"\tchannel ")
          in
          if List.length channels <> 2 then failwith ("channel occurrence lost\n" ^ output));
        if name = "continuation"
        then
          expect
            [ "recursion no;"
            ; {|zone "edge.test"|}
            ; {|file "file.db";|}
            ; "!192.0.2.0/24;"
            ];
        if name = "boundary"
        then
          expect
            [ {|view "first"|}; "recursion no;"; {|zone "edge.test"|}; {|file "db";|} ];
        if name = "crossed"
        then expect [ {|acl "branch"|}; "recursion no;"; "192.0.2.0/24;" ];
        if name = "payload"
        then expect [ {|dyndb "sample" "sample.so" { example.nil. arpa. };|} ];
        if name = "nested"
        then
          expect
            [ {|acl "staff"|}
            ; "192.0.2.0/24;"
            ; {|view "first"|}
            ; {|zone "edge.test"|}
            ; {|file "db";|}
            ];
        if name = "trailing" then expect [ "response-policy {"; "recursive-only no;" ];
        if name = "aliases"
        then (
          expect [ "type master;"; "type slave;" ];
          if
            not
              (String.includes
                 ~affix:
                   {|file "db";
type master;|}
                 text)
          then failwith "explicit zone type moved");
        if name = "included"
        then expect [ "type secondary;"; "primaries {"; "192.0.2.1;" ];
        if name = "roots"
        then (
          expect [ "type hint;"; "type redirect;" ];
          let visible line =
            String.ends_with ~suffix:"{" line
            || String.starts_with ~prefix:"include " line
          in
          match String.split_on_char '\n' text |> List.filter visible with
          | [ {|zone "." {|}; hint; "options {"; {|zone "." {|}; redirect ]
            when String.ends_with ~suffix:{|-root.inc";|} hint
                 && String.ends_with ~suffix:{|-redirect.inc";|} redirect -> ()
          | _ -> failwith "repeated zone declarations merged or reordered");
        if name = "shared"
        then (
          expect [ {|in-view "first";|}; "forward only;" ];
          if not (String.includes ~affix:"forward only;\nin-view \"first\";" text)
          then failwith "explicit in-view moved");
        if name = "forwarding"
        then
          expect
            [ {|acl "local"|}
            ; "recursion no;"
            ; {|file "db";|}
            ; {|in-view "inside";|}
            ; "forward only;"
            ; "192.0.2.1 port 5353;"
            ];
        if name = "ordered"
        then (
          expect [ "recursion no;"; "max-cache-ttl 3600;" ];
          let views =
            String.split_on_char '\n' output
            |> List.filter (String.starts_with ~prefix:"view ")
          in
          if views <> [ {|view "first" {|}; {|view "middle" {|}; {|view "last" {|} ]
          then failwith ("view order differs\n" ^ output));
        if name = "sockets"
        then
          expect
            [ "query-source 0.0.0.0 port 1053;"
            ; "query-source-v6 none;"
            ; "notify-source-v6 fe80::1%1 port 65535;"
            ; "port 53 source 192.0.2.1 port 53 source-v6 2001:db8::1 port 853"
            ; "192.0.2.1 port 5353;"
            ]
      | Error (out, err) -> failwith (name ^ " was rejected\n" ^ out ^ err))
  in
  List.iter check_document (Yojson.Safe.Util.to_assoc documents);
  let reference =
    sprintf
      {|
    acl "branch" { !192.0.2.9; 192.0.2.0/24; 2001:db8::/32; };
    options { rate-limit { responses-per-second 10; }; recursion no; };
    view "staff" {
      match-clients { "branch"; };
      zone "example.test" { type primary; file "%s"; };
    };
  |}
      file
  in
  let cli =
    match render schema (staff file) with
    | Ok output -> output
    | Error (out, err) -> failwith (out ^ err)
  in
  let text = get "staff" in
  if String.trim cli <> text || native "-p" text <> native "-p" reference
  then failwith ("nested BIND configuration differs\n" ^ cli ^ text);
  let expect name parts =
    let output = native "-p" (get name) in
    List.iter
      (fun affix ->
         if not (String.includes ~affix output)
         then failwith (sprintf "%s lost %s:\n%s" name affix output))
      parts
  in
  expect
    "endpoints"
    [ "max-cache-ttl 7200;"
    ; "fetches-per-server 4 fail;"
    ; "notify explicit;"
    ; "transfer-source-v6 2001:db8::1;"
    ; "\"ns.example.test\" port 53;"
    ; "stderr"
    ; "type secondary;"
    ; "\"upstream\" tls \"ephemeral\";"
    ; "192.0.2.1 port 5353;"
    ; "2001:db8::1;"
    ; "allow-transfer port 53 transport \"tcp\""
    ; "type forward;"
    ; "forward only;"
    ; "2001:db8::2 port 5353;"
    ; "type stub;"
    ; "type static-stub;"
    ];
  expect
    "listeners"
    [ "inet 127.0.0.1 port 9954"
    ; "inet ::1 port 8054"
    ; "read-only yes"
    ; "except-from"
    ; "\"example.test\";"
    ];
  expect "roots" [ "type redirect;"; "type mirror;" ];
  expect "hints" [ "type hint;" ];
  expect
    "policies"
    [ "dnssec-policy \"example\""
    ; "key-store \"local\""
    ; "listen-on port 53"
    ; "notify yes;"
    ];
  if not (String.includes ~affix:"example.test/IN: loaded serial 1" (native "-z" text))
  then failwith "named-checkconf did not load the staff zone"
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
  Probe.check_documents schema nix;
  check_documents schema nix;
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
