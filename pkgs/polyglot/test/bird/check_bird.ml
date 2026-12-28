open Printf

let item form args = `Assoc [ "form", `String form; "args", `Assoc args ]
let value form arg = item form [ "value", arg ]
let doc scope items = `Assoc [ "scope", `String scope; "items", `List items ]
let router = value "root.router-id" (`String "192.0.2.10")
let device name = item "root.protocol-device" [ "name", `String name; "body", `List [] ]
let local = value "bgp.local-as" (`Int 64512)
let neighbor = item "bgp.neighbor" [ "address", `String "192.0.2.11"; "as", `Int 64513 ]
let hold time = value "bgp.hold-time" (`Int time)

let timers passive =
  [ hold 30
  ; item "bgp.error-wait-time" [ "lower", `Int 5; "upper", `Int 60 ]
  ; value "bgp.passive" (`Bool passive)
  ]
;;

let peer ?(import = "all") fields =
  let policy name mode = value ("bgp.channel." ^ name) (`String mode) in
  let channel =
    value "bgp.ipv4" (`List [ policy "import" import; policy "export" "none" ])
  in
  item
    "root.protocol-bgp"
    [ "name", `String "transit4"; "body", `List ((local :: fields) @ [ channel ]) ]
;;

(* hand-written expectations also supply a complete file for BGP fragments *)
let header = "router id 192.0.2.10;"
let links = "protocol device links {\n\n}"
let remote = "neighbor 192.0.2.11 as 64513;"
let lines = String.concat "\n"

let block ?(policy = "all") fields =
  lines
    ([ "protocol bgp transit4 {"; "local as 64512;" ]
     @ fields
     @ [ "ipv4 {"; "import " ^ policy ^ ";"; "export none;"; "};"; "}" ])
;;

let file fields = lines [ header; links; block fields ]
let enclose fragment = file [ remote; fragment ]
let hold_line time = sprintf "hold time %d;" time

let native ?reject config =
  Probe.with_file (config ^ "\n") (fun path ->
    match reject, Probe.run "bird" [ "-p"; "-c"; path ] with
    | None, Ok _ -> ()
    | Some affix, Error (out, err) when String.includes ~affix (out ^ err) -> ()
    | Some reason, Ok _ -> failwith (sprintf "BIRD accepted %s\n%s" reason config)
    | _, Error (out, err) -> failwith (sprintf "BIRD rejected\n%s\n%s%s" config out err))
;;

let observe ?(args = []) name expected config =
  Probe.with_file (config ^ "\n") (fun path ->
    match Probe.run "bird-observe" (path :: name :: args) with
    | Ok output when String.trim output = expected -> ()
    | Ok output ->
      failwith (sprintf "BIRD stored %s\nExpected %s\n%s" output expected config)
    | Error (out, err) ->
      failwith (sprintf "BIRD observation failed\n%s%s\n%s" out err config))
;;

let channels schema cases =
  let open Yojson.Safe.Util in
  let cases = to_assoc cases in
  if List.length cases <> 13 then failwith "missing BGP channel examples";
  List.iter
    (fun (family, nix) ->
       let words = String.split_on_char '-' family in
       let table = List.hd words in
       let scope =
         if String.starts_with ~prefix:"flow" family then "bgp.flow." else "bgp.channel."
       in
       let policy tag content = value (scope ^ tag) (`String content) in
       let channel =
         value
           ("bgp." ^ family)
           (`List
               [ policy "table" "routes_a"
               ; policy "import" "none"
               ; policy "export" "none"
               ])
       in
       let session =
         item
           "root.protocol-bgp"
           [ "name", `String "transit6"
           ; ( "body"
             , `List
                 [ local
                 ; item
                     "bgp.neighbor"
                     [ "address", `String "2001:db8::1"; "as", `Int 64513 ]
                 ; channel
                 ] )
           ]
       in
       let input =
         doc
           "root"
           [ router
           ; item
               ("root.table-" ^ table)
               [ "name", `String "routes_a"; "value", `List [] ]
           ; device "links"
           ; session
           ]
       in
       let expected =
         lines
           [ header
           ; table ^ " table routes_a {\n\n};"
           ; links
           ; "protocol bgp transit6 {"
           ; "local as 64512;"
           ; "neighbor 2001:db8::1 as 64513;"
           ; String.concat " " words ^ " {"
           ; "table routes_a;"
           ; "import none;"
           ; "export none;"
           ; "};"
           ; "}"
           ]
       in
       match Probe.render schema input with
       | Ok cli when cli = expected ^ "\n" && to_string nix = expected -> native expected
       | _ -> failwith ("Unexpected BGP channel rendering for " ^ family))
    cases
;;

let copies () =
  let base =
    "local 2001:db8::2 as 64512; neighbor 2001:db8::1 as 64513; hold time 30; ipv6 { \
     import none; export none; };"
  in
  let config kind statements =
    lines
      [ header
      ; links
      ; kind ^ " bgp original { " ^ base ^ " }"
      ; "protocol bgp transit6 from original { " ^ statements ^ " }"
      ]
  in
  let verify kind changes expected =
    let text = config kind changes in
    native text;
    observe "transit6" expected text
  in
  verify "template" "" "2001:db8::2 64512 2001:db8::1 64513 30 0 5 - none/none";
  verify
    "template"
    "neighbor as 64512;"
    "2001:db8::2 64512 2001:db8::1 64512 30 64 5 - none/none";
  verify
    "protocol"
    "neighbor as 64512;"
    "2001:db8::2 64512 2001:db8::1 64512 30 0 5 - none/none";
  verify
    "template"
    "hold time 31; hold time 32; direct; multihop 3; ipv6 { export all; };"
    "2001:db8::2 64512 2001:db8::1 64513 32 3 5 - none/all";
  verify
    "template"
    "hold time 32; hold time 31; multihop 3; direct;"
    "2001:db8::2 64512 2001:db8::1 64513 31 0 5 - none/none";
  native
    ~reject:"Only one neighbor per BGP instance"
    (config "template" "neighbor 2001:db8::4;");
  native ~reject:"Multiple ipv6 channels" (config "template" "ipv6 {}; ipv6 {};")
;;

let includes schema renders =
  let include_file path = value "root.include" (`String path) in
  let templates = "include \"templates.conf\";"
  and peers = "include \"peers.conf\";" in
  let prelude = lines [ templates; peers; header; links ] in
  let render =
    Probe.render
      schema
      (doc
         "root"
         [ include_file "templates.conf"
         ; include_file "peers.conf"
         ; router
         ; device "links"
         ])
  in
  if
    Yojson.Safe.Util.(member "prelude" renders |> to_string) <> prelude
    || render <> Ok (prelude ^ "\n")
  then failwith "incorrect BIRD include order";
  let parent =
    "template bgp upstream { local as 64512; ipv6 { import none; export none; }; }"
  in
  let child = "protocol bgp transit6 from upstream { neighbor 2001:db8::1 as 64513; }" in
  let dir = Filename.temp_dir "polyglot" ".includes" in
  let path = Filename.concat dir in
  let write file text =
    Out_channel.with_open_bin (path file) (fun oc -> output_string oc (text ^ "\n"))
  in
  let check expect text =
    write "bird.conf" text;
    match expect, Probe.run "bird" [ "-p"; "-c"; path "bird.conf" ] with
    | true, Ok _ -> ()
    | false, Error (out, err) when String.includes ~affix:"CF_SYM_UNDEFINED" (out ^ err)
      -> ()
    | _ -> failwith ("unexpected BIRD include result for " ^ text)
  in
  Fun.protect
    ~finally:(fun () ->
      Array.iter (fun name -> Sys.remove (path name)) (Sys.readdir dir);
      Sys.rmdir dir)
    (fun () ->
       write "templates.conf" parent;
       write "peers.conf" child;
       write "middle.conf" "exchanges; protocol device links { scan time";
       let splice =
         Yojson.Safe.Util.(
           renders |> member "documents" |> member "splice" |> member "text" |> to_string)
       in
       if
         splice
         <> lines
              [ "router id 192.0.2.10 ; ipv6 table"; "include \"middle.conf\";"; "8 ; }" ]
       then failwith ("unexpected BIRD include boundary: " ^ splice);
       check true splice;
       check true prelude;
       let placed =
         Yojson.Safe.Util.(
           renders |> member "documents" |> member "placed" |> member "text" |> to_string)
       in
       if placed <> lines [ header; links; templates; peers ]
       then failwith ("unexpected explicit include order: " ^ placed);
       check true placed;
       write
         "names.conf"
         (lines
            [ "define INTERVAL = 30; define AS_INTERNAL = 64512; ipv4 table edge_routes;"
            ; "function transit_cost(int m; int n) -> int { return m + n; }"
            ; "filter discard { reject; }"
            ; "template bgp core { local as 64512; }"
            ]);
       let borrowed =
         Yojson.Safe.Util.(
           renders
           |> member "documents"
           |> member "borrowed"
           |> member "text"
           |> to_string)
       in
       check true borrowed;
       check true (lines [ header; links; parent; peers ]);
       check false (lines [ peers; header; links; parent ]))
;;

(* the renderer accepts a declaration order exactly when BIRD does *)
let binding schema cases =
  let open Yojson.Safe.Util in
  let render items =
    match Probe.render schema (doc "root" items) with
    | Ok text -> Some text
    | Error _ -> None
  in
  (* isolated declarations carry no order, so they also spell the rejected cases *)
  let isolated items =
    List.map (fun item -> Option.get (render [ item ])) items |> String.concat ""
  in
  let accepts items =
    let text = isolated items in
    if render items = None then failwith ("Rejected order\n" ^ text);
    native text
  in
  let refuses text items =
    if render items <> None then failwith ("Accepted order\n" ^ text);
    native ~reject:"syntax error" text
  in
  let items document = member "items" document |> to_list in
  let split document =
    match List.rev (items document) with
    | user :: used :: rest -> List.rev rest, used, user
    | _ -> failwith "missing binding case"
  in
  let ordered (_, case) =
    accepts (items (member "sorted" case));
    let given = member "given" case in
    accepts (items given);
    let rest, used, user = split given in
    let reversed = rest @ [ user; used ] in
    refuses (isolated reversed) reversed
  in
  List.iter ordered (to_assoc (member "ordered" cases));
  List.iter (fun case -> accepts (items case)) (to_list (member "hidden" cases));
  let named = items (member "named" cases) in
  accepts named;
  (* the name of a protocol hides an equal keyword in its body *)
  let rename = function
    | `Assoc fields when List.assoc "form" fields = `String "root.protocol-static" ->
      let args = List.assoc "args" fields |> to_assoc |> List.remove_assoc "name" in
      item "root.protocol-static" (("name", `String "disabled") :: args)
    | other -> other
  in
  let hidden =
    Re.replace_string (Re.compile (Re.str "static idle")) ~by:"static disabled"
  in
  refuses (hidden (isolated named)) (List.map rename named);
  let self = `Assoc [ "name", `String "self"; "value", member "self" cases ] in
  let base = List.filteri (fun i _ -> i < 2) named in
  refuses
    (isolated base ^ "define self = self;")
    (base @ [ `Assoc [ "form", `String "root.syntax-define"; "args", self ] ])
;;

let dependencies rendered =
  let callee =
    "function transit_cost(int link_cost) -> int {\nreturn (link_cost + 1);\n}"
  in
  let caller =
    "function adjusted_med(int link_cost) -> int {\n\
     return (transit_cost(link_cost) + 10);\n\
     }"
  in
  let filter = "filter set_med {\nbgp_med = adjusted_med(4);\naccept;\n}" in
  let session = block ~policy:"filter set_med" [ remote ] in
  let file declarations = lines (header :: links :: declarations) in
  (* check the emitted header order independently of the exact text comparison *)
  let declaration line =
    match String.split_on_char ' ' line with
    | "function" :: signature :: _ -> Some (List.hd (String.split_on_char '(' signature))
    | "filter" :: name :: _ | "protocol" :: _ :: name :: _ -> Some name
    | _ -> None
  in
  let schedule = String.split_on_char '\n' rendered |> List.filter_map declaration in
  let declared = [ "links"; "adjusted_med"; "set_med"; "transit4"; "transit_cost" ] in
  let edges =
    [ [ "transit_cost"; "adjusted_med" ]; [ "adjusted_med"; "set_med"; "transit4" ] ]
  in
  if not (Polyglot_extracted.Schedule.check String.equal declared edges schedule)
  then failwith "Nix output dropped, duplicated or misplaced a BIRD declaration";
  let expected = file [ callee; caller; filter; session ] in
  if not (String.equal expected rendered)
  then
    failwith
      (sprintf "Wrong dependency order\nExpected\n%s\nReceived\n%s" expected rendered);
  native rendered;
  let mutual =
    "function transit_cost(int link_cost) -> int { return adjusted_med(link_cost); }"
  in
  List.iter
    (fun declarations -> native ~reject:"CF_SYM_UNDEFINED" (file declarations))
    [ [ caller; callee; filter; session ]
    ; [ filter; callee; caller; session ]
    ; [ callee; caller; session; filter ]
    ; [ mutual; caller ]
    ];
  native
    ~reject:"not a function"
    (file
       [ callee
       ; "function adjusted_med(int transit_cost) -> int { return transit_cost(1); }"
       ]);
  (* BIRD defines a function before parsing its body *)
  native
    (file
       [ "function halve_to_unit(int link_cost) -> int { if link_cost > 1 then return \
          halve_to_unit(link_cost / 2); return link_cost; }"
       ])
;;

let () =
  let schema, renders =
    match Sys.argv with
    | [| _; schema; file |] -> schema, Yojson.Safe.from_file file
    | _ -> failwith "Usage: check_bird SCHEMA RENDERS_JSON"
  in
  Reductions.check schema;
  copies ();
  includes schema renders;
  Queries.check schema renders;
  channels schema Yojson.Safe.Util.(member "channels" renders);
  binding schema Yojson.Safe.Util.(member "binding" renders);
  let check ?reject ?(wrap = Fun.id) name input expected =
    let compare source expected text =
      if not (String.equal expected text)
      then
        failwith (sprintf "%s %s\nExpected\n%s\nReceived\n%s" source name expected text);
      native ?reject (wrap text)
    in
    compare "Nix" expected Yojson.Safe.Util.(member name renders |> to_string);
    match Probe.render schema input with
    | Ok output -> compare "Polyglot" (expected ^ "\n") output
    | Error (out, err) -> failwith (sprintf "Cannot render %s\n%s%s" name out err)
  in
  let invalid input =
    match Probe.render schema input with
    | Error ("", err) when String.trim err <> "" -> ()
    | _ -> failwith ("Expected a render error for " ^ Yojson.Safe.to_string input)
  in
  check
    "syntax"
    Yojson.Safe.Util.(member "input" renders)
    (lines [ "router id 192.0.2.10 ;"; links ]);
  invalid (doc "root" [ value "root.include" (`String "") ]);
  List.iter
    (fun (word, arg) ->
       let shadow =
         item
           "root.define"
           [ "name", `String word; "value", `Int (Bool.to_int (not arg)) ]
       in
       invalid (doc "root" [ shadow; peer [ value "bgp.disabled" (`Bool arg) ] ]))
    [ "on", true; "off", false ];
  List.iter
    (fun (word, option) ->
       let shadow = item "root.define" [ "name", `String word; "value", `Int 1 ] in
       invalid (doc "root" [ shadow; peer [ item ("bgp." ^ option) [] ] ]))
    [ "aware", "graceful-restart-aware"; "graceful", "bfd-graceful" ];
  let metric = `Assoc [ "attribute", `String "bgp_med" ] in
  let read =
    item
      "root.function"
      [ "name", `String "read_metric"
      ; "return", `String "int"
      ; "exec", `List [ `Assoc [ "return", metric ] ]
      ]
  in
  let shadow = item "root.define" [ "name", `String "bgp_med"; "value", `Int 23 ] in
  invalid (doc "root" [ shadow; read ]);
  let bgp ?name ?parent kind body =
    let field key = function
      | None -> []
      | Some s -> [ key, `String s ]
    in
    let anonymous = if Option.is_none name then "anonymous-" else "" in
    item
      ("root." ^ anonymous ^ kind ^ "-bgp")
      (field "name" name @ field "from" parent @ [ "body", `List body ])
  in
  let channel ?(import = "none") family =
    value
      ("bgp." ^ family)
      (`List
          [ value "bgp.channel.import" (`String import)
          ; value "bgp.channel.export" (`String "none")
          ])
  in
  let shadow = item "root.define" [ "name", `String "rx"; "value", `Int 1 ] in
  let paths = value "bgp.channel.add-paths" (`String "rx") in
  let template fields = bgp ~name:"check_peer" "template" fields in
  invalid (doc "root" [ shadow; template [ value "bgp.ipv4" (`List [ paths ]) ] ]);
  let shadow = item "root.define" [ "name", `String "off"; "value", `Int 24 ] in
  let limit =
    value
      "bgp.channel.statements"
      (Yojson.Safe.from_string
         {|{"channel_item":[{"channel_item_":[{"RECEIVE LIMIT limit_spec":[{"OFF":[]}]}]}]}|})
  in
  invalid (doc "root" [ shadow; template [ value "bgp.ipv4" (`List [ limit ]) ] ]);
  let wrong = value "bgp.flow.base-table" (`String "master6") in
  invalid (doc "root" [ template [ value "bgp.flow4" (`List [ wrong ]) ] ]);
  let upstream = bgp ~name:"upstream" "template" [ local; hold 30 ] in
  let transit =
    bgp
      ~name:"transit6"
      ~parent:"upstream"
      "protocol"
      [ item "bgp.neighbor" [ "address", `String "2001:db8::1"; "as", `Int 64513 ]
      ; channel "ipv4"
      ; channel "ipv6"
      ]
  in
  let inherited = [ router; device "links"; upstream; transit ] in
  let inherited_text =
    lines
      [ header
      ; links
      ; "template bgp upstream {"
      ; "local as 64512;"
      ; hold_line 30
      ; "}"
      ; "protocol bgp transit6 from upstream {"
      ; "neighbor 2001:db8::1 as 64513;"
      ; "ipv4 {"
      ; "import none;"
      ; "export none;"
      ; "};"
      ; "ipv6 {"
      ; "import none;"
      ; "export none;"
      ; "};"
      ; "}"
      ]
  in
  check "inherited" (doc "root" inherited) inherited_text;
  let fields = "- 64512 2001:db8::1 64513 30 0 5 none/none none/none" in
  observe "transit6" fields inherited_text;
  let copy_as kind name multihop =
    let symbol = `Assoc [ "symbol", `String "AS_INTERNAL" ] in
    let original =
      bgp
        ~name:"original"
        kind
        [ value "bgp.local-address" (`String "2001:db8::2")
        ; value "bgp.local-port" (`Int 179)
        ; value "bgp.local-as" symbol
        ; item
            "bgp.neighbor"
            [ "address", `String "2001:db8::1"; "as", `Int 64513; "port", `Int 179 ]
        ; hold 30
        ; channel "ipv6"
        ]
    in
    let child =
      bgp
        ~name:"transit6"
        ~parent:"original"
        "protocol"
        [ item "bgp.neighbor" [ "as", symbol; "peer-type", `String "internal" ] ]
    in
    let define =
      item "root.define" [ "name", `String "AS_INTERNAL"; "value", `Int 64512 ]
    in
    let expected =
      lines
        [ header
        ; "define AS_INTERNAL = 64512;"
        ; links
        ; kind ^ " bgp original {"
        ; "local 2001:db8::2;"
        ; "local port 179;"
        ; "local as AS_INTERNAL;"
        ; "neighbor 2001:db8::1 port 179 as 64513;"
        ; "hold time 30;"
        ; "ipv6 {"
        ; "import none;"
        ; "export none;"
        ; "};"
        ; "}"
        ; "protocol bgp transit6 from original {"
        ; "neighbor as AS_INTERNAL internal;"
        ; "}"
        ]
    in
    check name (doc "root" [ router; define; device "links"; original; child ]) expected;
    observe
      "transit6"
      (sprintf "2001:db8::2 64512 2001:db8::1 64512 30 %d 5 - none/none" multihop)
      expected;
    invalid
      (doc
         "root"
         [ define
         ; original
         ; bgp ~name:"duplicate_addr" ~parent:"original" "protocol" [ neighbor ]
         ]);
    invalid (doc "root" [ original; child ])
  in
  copy_as "template" "copyTemplate" 64;
  copy_as "protocol" "copyProtocol" 0;
  let chain =
    inherited
    @ [ bgp ~name:"core" ~parent:"transit6" "template" []
      ; bgp ~name:"backup" ~parent:"core" "protocol" []
      ]
  in
  let chain_text =
    lines
      [ inherited_text
      ; "template bgp core from transit6 {\n\n}"
      ; "protocol bgp backup from core {\n\n}"
      ]
  in
  check "chain" (doc "root" chain) chain_text;
  observe "backup" fields chain_text;
  Probe.check_documents schema renders;
  let rendered name =
    Yojson.Safe.Util.(
      renders |> member "documents" |> member name |> member "text" |> to_string)
  in
  let global = rendered "global" in
  native global;
  observe ~args:[ "--defaults" ] "monitored" "edge-paris 90 1" global;
  observe ~args:[ "--defaults" ] "normal" "edge-paris 90 0" global;
  native (rendered "additional");
  let timing = rendered "timers" in
  native timing;
  observe ~args:[ "--timers" ] "monitored" "4294967000 2 4294967295" timing;
  let warning arg =
    value "root.global-watchdog-warning" (value "duration.microseconds.ms" arg)
  in
  invalid (doc "root" [ warning (`Int 4294968) ]);
  invalid
    (doc
       "root"
       [ item "root.define" [ "name", `String "WARNING"; "value", `Int 4294968 ]
       ; warning (`Assoc [ "symbol", `String "WARNING" ])
       ]);
  let period arg = value "table.prefix.gc-period" (value "duration.gc.ms" arg) in
  let table_period arg =
    item "root.table-ipv4" [ "name", `String "cache"; "value", `List [ period arg ] ]
  in
  invalid (doc "root" [ table_period (`Int 0) ]);
  invalid
    (doc
       "root"
       [ item "root.define" [ "name", `String "PERIOD"; "value", `Int 0 ]
       ; table_period (`Assoc [ "symbol", `String "PERIOD" ])
       ]);
  let limit = rendered "limit" in
  native limit;
  observe
    "admit_metric"
    (lines [ "- F_REJECT -"; "0 F_ACCEPT 0"; "7 F_ACCEPT 7"; "8 F_REJECT 8" ])
    limit;
  let applications = rendered "applications" in
  native applications;
  observe
    "admit"
    (lines [ "- F_ACCEPT -"; "0 F_ACCEPT 0"; "7 F_ACCEPT 7"; "8 F_ACCEPT 8" ])
    applications;
  let conditional = rendered "conditional" in
  native conditional;
  observe
    "prefer_customer"
    (lines [ "- F_ACCEPT -"; "0 F_ACCEPT 0"; "7 F_ACCEPT 7"; "8 F_ACCEPT 8" ])
    conditional;
  List.iter
    (fun name ->
       observe
         name
         (lines [ "- F_REJECT -"; "0 F_REJECT 0"; "7 F_REJECT 7"; "8 F_REJECT 8" ])
         conditional)
    [ "reject_transit"; "check_local" ];
  observe
    ~args:[ "--channel" ]
    "transit4"
    "300 1 1 24 1 core_routes backbone"
    (rendered "directives");
  let fields =
    Yojson.Safe.Util.(renders |> member "documents" |> keys)
    |> List.filter (String.starts_with ~prefix:"fields-")
  in
  List.iter
    (fun name ->
       native
         Yojson.Safe.Util.(
           renders |> member "documents" |> member name |> member "text" |> to_string))
    ("families"
     :: "interfaces"
     :: "copies"
     :: "shared"
     :: "routes"
     :: "names"
     :: "locals"
     :: "switches"
     :: "special"
     :: "numbered"
     :: "aliases"
     :: fields);
  let output name = Yojson.Safe.Util.(member name renders |> to_string) in
  let headers =
    String.split_on_char '\n' (output "chain")
    |> List.filter_map (fun line ->
      match String.split_on_char ' ' line with
      | ("template" | "protocol") :: "bgp" :: name :: _ -> Some name
      | _ -> None)
  in
  if
    not
      (Polyglot_extracted.Schedule.check
         String.equal
         [ "core"; "upstream"; "backup"; "transit6" ]
         [ [ "upstream"; "transit6" ]; [ "transit6"; "core" ]; [ "core"; "backup" ] ]
         headers)
  then failwith "Nix output changed BGP copy dependencies";
  let anonymous = item "root.anonymous-protocol-device" [ "body", `List [] ] in
  let implicit = bgp "template" [] in
  let explicit = bgp ~name:"bgp1" "template" [] in
  let prior =
    bgp ~name:"transit6" ~parent:"bgp1" "protocol" [ local; neighbor; channel "ipv4" ]
  in
  let accepted items =
    match Probe.render schema (doc "root" (router :: device "links" :: items)) with
    | Ok output -> native output
    | Error (_, err) -> failwith ("Unexpected rejection of BIRD symbols: " ^ err)
  in
  let table family name =
    item ("root.table-" ^ family) [ "name", `String name; "value", `List [] ]
  in
  let report name =
    item
      "root.template-aggregator"
      [ "name", `String "report"
      ; "body", `List [ value "aggregator.table" (`String name) ]
      ]
  in
  let template protocol statement =
    item
      ("root.template-" ^ protocol)
      [ "name", `String "validation"; "body", `List [ statement ] ]
  in
  let distance metric = template "ripng" (value "ripng.infinity" metric) in
  let table_limit = [ table "ipv4" "local"; table "roa6" (String.make 61 'r') ] in
  if Yojson.Safe.Util.(member "restricted" renders |> to_bool)
  then List.iter (fun entry -> invalid (doc "root" [ entry ])) table_limit
  else accepted table_limit;
  accepted [ table "ipv4" "master4"; table "ipv6" "master6" ];
  accepted [ explicit; implicit ];
  accepted [ implicit; prior ];
  native
    ~reject:"already defined"
    (lines [ header; links; "template bgp {} template bgp bgp1 {}" ]);
  native ~reject:"already defined" (lines [ header; links; "ipv6 table master4;" ]);
  let session = [ local; neighbor; channel ~import:"all" "ipv4" ] in
  let entries =
    [ router
    ; bgp ~name:"upstream" "template" session
    ; anonymous
    ; bgp "template" []
    ; bgp ~parent:"upstream" "template" []
    ; bgp ~parent:"upstream" "protocol" []
    ; bgp "protocol" session
    ]
  in
  let body =
    lines
      [ "local as 64512;"; remote; "ipv4 {"; "import all;"; "export none;"; "};"; "}" ]
  in
  check
    "anonymous"
    (doc "root" entries)
    (lines
       [ header
       ; "template bgp upstream {"
       ; body
       ; "protocol device {\n\n}"
       ; "template bgp {\n\n}"
       ; "template bgp from upstream {\n\n}"
       ; "protocol bgp from upstream {\n\n}"
       ; "protocol bgp {"
       ; body
       ]);
  List.iter
    (fun items -> invalid (doc "root" items))
    [ [ implicit; explicit ]
    ; [ explicit; implicit; bgp ~name:"bgp2" "template" [] ]
    ; [ anonymous; bgp ~name:"device1" "template" [] ]
    ; [ bgp ~name:"master4" "template" [] ]
    ; [ table "ipv6" "master4" ]
    ; [ report "missing" ]
    ; [ template "evpn" (value "evpn.vni" (`Int 16777216)) ]
    ; [ item "root.define" [ "name", `String "VNI_HIGH"; "value", `Int 16777217 ]
      ; template "evpn" (value "evpn.vni" (`Assoc [ "symbol", `String "VNI_HIGH" ]))
      ]
    ; [ template "bmp" (value "bmp.tx-buffer-limit" (`Int 4194304)) ]
    ; [ template "bmp" (value "bmp.system-name" (`String "")) ]
    ; [ template "bmp" (value "bmp.system-description" (`String (String.make 256 'x'))) ]
    ; [ template "bgp" (value "bgp.dynamic-name" (`String "peer%")) ]
    ; [ template "bgp" (value "bgp.dynamic-name" (`String (String.make 49 'x'))) ]
    ; [ template "bgp" (value "bgp.interface" (`String "abcdefghijklmnop")) ]
    ; [ template "direct" (value "direct.vrf" (`String "abcdefghijklmnop")) ]
    ; [ template "direct" (value "direct.description" (`String (String.make 4096 'x'))) ]
    ; [ template
          "ospf"
          (item "ospf.ecmp-limit" [ "enabled", `Bool true; "limit", `Int 260 ])
      ]
    ; [ distance (`Int 272) ]
    ; [ item "root.define" [ "name", `String "RIP_HIGH"; "value", `Int 272 ]
      ; distance (`Assoc [ "symbol", `String "RIP_HIGH" ])
      ]
    ; [ report "backup"; table "ipv4" "backup" ]
    ; [ device "backup"; report "backup" ]
    ; [ bgp
          "template"
          [ value "bgp.ipv6" (`List [ value "bgp.channel.table" (`String "master4") ]) ]
      ]
    ; [ transit ]
    ; [ transit; upstream ]
    ; [ device "upstream"; transit ]
    ; [ anonymous; device "links" ]
    ; [ bgp ~name:"edge" ~parent:"edge" "protocol" [] ]
    ; [ peer
          ~import:"none"
          [ value "bgp.ipv6" (`List [ value "bgp.channel.table" (`String "missing") ]) ]
      ]
    ];
  let root fields = doc "root" [ router; device "links"; peer fields ] in
  let updates =
    [ hold 31, "hold time 31;"
    ; hold 32, "hold time 32;"
    ; item "bgp.direct" [], "direct;"
    ; value "bgp.multihop" (`Int 3), "multihop 3;"
    ; value "bgp.start-delay-time" (`Int 10), "start delay time 10;"
    ; value "bgp.connect-delay-time" (`Int 20), "connect delay time 20;"
    ]
  in
  let writes name updates state =
    let body, text = List.split updates in
    let fields = body @ [ local; neighbor; channel ~import:"all" "ipv4" ] in
    let input =
      doc "root" [ router; device "links"; bgp ~name:"transit4" "protocol" fields ]
    in
    let expected =
      lines
        ([ header; links; "protocol bgp transit4 {" ]
         @ text
         @ [ "local as 64512;"
           ; remote
           ; "ipv4 {"
           ; "import all;"
           ; "export none;"
           ; "};"
           ; "}"
           ])
    in
    check name input expected;
    observe "transit4" ("- 64512 192.0.2.11 64513 " ^ state ^ " all/none -") expected
  in
  writes "writes" updates "32 3 20";
  writes "reverseWrites" (List.rev updates) "31 0 10";
  let flags =
    [ "direct"
    ; "multihop-default"
    ; "allow-local-as-default"
    ; "graceful-restart-aware"
    ; "long-lived-graceful-restart-aware"
    ; "bfd-graceful"
    ]
    |> List.map (fun name -> item ("bgp." ^ name) [])
  in
  check
    "keywords"
    (doc "root" [ router; device "links"; bgp ~name:"edge_session" "template" flags ])
    (lines
       [ header
       ; links
       ; "template bgp edge_session {"
       ; "direct;"
       ; "multihop;"
       ; "allow local as;"
       ; "graceful restart aware;"
       ; "long lived graceful restart aware;"
       ; "bfd graceful;"
       ; "}"
       ]);
  let delay = "error wait time 5, 60;" in
  let syntax ?reject statement =
    native ?reject (lines [ "define RETRY_MIN = 30;"; enclose statement ])
  in
  List.iter
    (fun s -> syntax s)
    [ "hold time (RETRY_MIN * 3);"
    ; "error wait time (RETRY_MIN + 2), 90;"
    ; "error wait time RETRY_MIN, (RETRY_MIN * 3);"
    ];
  List.iter
    (fun s -> syntax ~reject:"syntax error" s)
    [ "hold time RETRY_MIN * 3;"
    ; "error wait time RETRY_MIN + 2, 90;"
    ; "error wait time RETRY_MIN, RETRY_MIN * 3;"
    ; "error wait time RETRY_MIN 90;"
    ; "error wait time RETRY_MIN;"
    ];
  let full = file [ remote; "hold time 30;"; delay; "passive on;" ] in
  check "full" (root (neighbor :: timers true)) full;
  let session = [ neighbor; hold 30; value "bgp.passive" (`Bool true) ] in
  check
    "named"
    (doc "root" [ router; device "links"; peer ~import:"none" session ])
    (lines
       [ header; links; block ~policy:"none" [ remote; "hold time 30;"; "passive on;" ] ]);
  let bind name n = item "root.define" [ "name", `String name; "value", `Int n ] in
  let define = bind "SESSION_HOLD" in
  let symbol name = `Assoc [ "symbol", `String name ] in
  let reference = value "bgp.hold-time" (symbol "SESSION_HOLD") in
  let retry = bind "RETRY_MAX" 90 in
  let wait =
    item
      "bgp.error-wait-time"
      [ "lower", symbol "SESSION_HOLD"; "upper", symbol "RETRY_MAX" ]
  in
  (* both spellings write connect_delay_time, so explicit order matters *)
  let delays =
    doc
      "bgp"
      [ value "bgp.connect-delay-time" (`Int 20); value "bgp.start-delay-time" (`Int 10) ]
  in
  (match Probe.render schema delays with
   | Ok ("connect delay time 20;\nstart delay time 10;\n" as text) ->
     native (enclose text)
   | _ -> failwith "CLI changed the order of aliased assignments");
  let definition = define 30 in
  let use = peer [ neighbor; reference ] in
  List.iter
    (fun body -> invalid (doc "root" body))
    [ [ use ]
    ; [ use; definition ]
    ; [ define 2; use ]
    ; [ definition; peer [ neighbor; wait ] ]
    ; [ retry; peer [ neighbor; wait ] ]
    ; [ definition; definition; use ]
    ; [ device "SESSION_HOLD"; use ]
    ];
  (match Probe.render schema (doc "bgp" [ reference ]) with
   | Ok "hold time SESSION_HOLD;\n" -> ()
   | _ -> failwith "BGP fragments may use external definitions");
  List.iter
    (fun (field, maximum) ->
       let sample n = doc "bgp" [ value ("bgp." ^ field) (`Int n) ] in
       invalid (sample (maximum + 1));
       match Probe.render schema (sample maximum) with
       | Ok _ -> ()
       | _ -> failwith ("Unexpected upper bound for " ^ field))
    [ "send-hold-time", 2147483647; "allow-local-as", 2147483646 ];
  check
    "symbolic"
    (doc
       "root"
       [ router; retry; definition; device "links"; peer [ neighbor; reference; wait ] ])
    (lines
       [ header
       ; "define RETRY_MAX = 90;"
       ; "define SESSION_HOLD = 30;"
       ; links
       ; block
           [ remote
           ; "hold time SESSION_HOLD;"
           ; "error wait time SESSION_HOLD, RETRY_MAX;"
           ]
       ]);
  List.iter
    (fun s -> invalid (doc "bgp" [ value "bgp.interface" (`String s) ]))
    [ "uplink\"; passive on;"; "line\nbreak"; "line\rbreak" ];
  dependencies Yojson.Safe.Util.(member "dependencies" renders |> to_string);
  let adjusted_med =
    {|
function adjusted_med(int base_med; int link_cost) -> int {
int total_med;
total_med = (base_med + link_cost);
total_med = (total_med + bgp_med);
return (total_med / 2);
}
|}
    |> String.trim
  in
  let med = "filter set_med {\nbgp_med = adjusted_med(10, 4);\naccept;\n}" in
  check
    "adjusted_med"
    Yojson.Safe.Util.(member "adjustedMedInput" renders)
    (lines
       [ header; links; adjusted_med; med; block ~policy:"filter set_med" [ remote ] ]);
  (* input MED, filter result and output MED, with - for an absent attribute *)
  observe
    "set_med"
    (lines [ "- F_ERROR -"; "0 F_ACCEPT 7"; "7 F_ACCEPT 10"; "8 F_ACCEPT 11" ])
    (output "adjusted_med");
  observe
    "set_med"
    (lines [ "- F_ACCEPT 15"; "0 F_ACCEPT 15"; "7 F_ACCEPT 15"; "8 F_ACCEPT 15" ])
    (output "dependencies");
  let constant =
    item
      "root.function"
      [ "name", `String "maxval"
      ; "return", `String "int"
      ; "exec", `List [ `Assoc [ "return", `Int 4294967295 ] ]
      ]
  in
  let drop =
    item
      "root.filter"
      [ "name", `String "drop_route"; "exec", `List [ `String "reject" ] ]
  in
  check
    "constant"
    (doc "root" [ router; device "links"; constant; drop ])
    (lines
       [ header
       ; links
       ; "function maxval() -> int {\nreturn 4294967295;\n}"
       ; "filter drop_route {\nreject;\n}"
       ]);
  observe
    "drop_route"
    (lines [ "- F_REJECT -"; "0 F_REJECT 0"; "7 F_REJECT 7"; "8 F_REJECT 8" ])
    (output "constant");
  native
    ~reject:"expects 2 arguments"
    (lines
       [ header
       ; links
       ; adjusted_med
       ; "filter invalid_arity { bgp_med = adjusted_med(10); accept; }"
       ]);
  check "omitted" (root [ neighbor ]) (file [ remote ]);
  let explicit = doc "root" [ router; peer [ neighbor ]; device "links" ] in
  let expected = lines [ header; block [ remote ]; links; "" ] in
  (match Probe.render schema explicit with
   | Ok rendered when rendered = expected -> native rendered
   | _ -> failwith "CLI changed explicit declaration order");
  check ~reject:"Neighbor must be configured" "missing" (root []) (file []);
  check
    ~wrap:enclose
    "disabled"
    (doc "bgp" (timers false))
    (lines [ "hold time 30;"; delay; "passive off;" ]);
  List.iter
    (fun (name, n) -> check ~wrap:enclose name (doc "bgp" [ hold n ]) (hold_line n))
    [ "zero", 0; "minimum", 3; "maximum", 65535 ];
  List.iter
    (fun n ->
       invalid (doc "bgp" [ hold n ]);
       native ~reject:"Hold time must be in range" (enclose (hold_line n)))
    [ 1; 2; 65536 ];
  List.iter
    invalid
    [ doc "root" [ hold 30 ]
    ; doc "root" [ router; router ]
    ; doc "root" [ device "bad ;" ]
    ; doc "root" [ device (String.make 65 'x') ]
    ; root [ router ]
    ; root [ item "bgp.error-wait-time" [ "lower", `Int 5 ] ]
    ; root [ item "bgp.neighbor" [ "address", `String "192.0.2.256"; "as", `Int 64513 ] ]
    ];
  (* BIRD accepts both edits, while the requested values distinguish them *)
  List.iter
    (fun changed ->
       native changed;
       if String.equal full changed then failwith ("Missed mutation\n" ^ changed))
    [ file [ "neighbor 192.0.2.11 as 64514;"; "hold time 30;"; delay; "passive on;" ]
    ; file [ remote; "hold time 30;"; "error wait time 60, 5;"; "passive on;" ]
    ];
  print_endline "BIRD passed peer, channel, program, ordering and mutation tests"
;;
