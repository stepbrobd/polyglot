open Polyglot
open Schema

let ok = function
  | Ok x -> x
  | Error message -> Alcotest.fail message
;;

let schema =
  let form = form ~origins:[ origin "example" 1 ] in
  let field key kind =
    form key [ "value", kind ] [ Literal (key ^ " "); Argument "value"; Literal ";" ]
  in
  let member =
    form
      ~cardinality:Many
      "member"
      [ "label", Schema.identifier (); "fields", Block "fields" ]
      [ Literal "member "
      ; Argument "label"
      ; Literal " {"
      ; Argument "fields"
      ; Literal "}"
      ]
  in
  let matches = Series { scope = "match"; separator = " "; terminator = ";" } in
  let variants =
    let tag name kind before after =
      form name [ "value", kind ] [ Literal before; Argument "value"; Literal after ]
    in
    { id = "match"
    ; forms =
        [ tag "network" (Schema.address ~prefix:Full ~zone:true ()) "" ""
        ; tag "negate" (Variant "match") "!" ""
        ; tag "group" matches "{ " " }"
        ]
    }
  in
  let fields =
    [ form
        "accept"
        [ "value", matches ]
        [ Literal "accept { "; Argument "value"; Literal " };" ]
    ; field "source" (Quoted { min_length = 1; max_length = 12; forbid = "\\" })
    ; field "port" (Integer [ 0L, 0L; 3L, 65535L ])
    ; form
        "listen"
        [ "address", Schema.address ()
        ; "port", Schema.optional ~prefix:" port " (Integer [ 0L, 65535L ])
        ; "allow", Schema.optional ~prefix:" allow { " ~suffix:" }" matches
        ]
        [ Literal "listen "
        ; Argument "address"
        ; Argument "port"
        ; Argument "allow"
        ; Literal ";"
        ]
    ; field "word" Word
    ; field "label" (Escaped None)
    ; field "plugin" Braced
    ; field "character" (Lexeme "[^a]")
    ; field "size" (Lexeme "[0-9]+[KMG]?")
    ; field "address" (Schema.address ~family:V4 ())
    ; field "peer" (Schema.address ())
    ; field
        "via"
        (Or_token { item = Schema.address ~family:V6 (); tokens = [ "*"; "none" ] })
    ; field
        "auto"
        (Or_token { item = Boolean { yes = "yes"; no = "no" }; tokens = [ "auto" ] })
    ; field "tag" (Enum [ "a"; "b" ])
    ; field "import" (Or_token { tokens = [ "all"; "none" ]; item = Variant "policy" })
    ; field "enable" (Boolean { yes = "on"; no = "off" })
    ]
  in
  check
    { language = "test"
    ; version = "1"
    ; compiler = "test"
    ; url = None
    ; files = [ "example", Source.digest "example" ]
    ; root = "root"
    ; identifier = Some { pattern = "[a-zA-Z_][a-zA-Z0-9_]{0,3}"; quote = None }
    ; grammar = None
    ; program = None
    ; resolve = None
    ; scopes =
        [ variants
        ; { id = "policy"
          ; forms =
              [ form
                  "filter"
                  [ "ref", Schema.identifier () ]
                  [ Literal "filter "; Argument "ref" ]
              ]
          }
        ; { id = "root"; forms = [ member ] }
        ; { id = "fields"; forms = fields }
        ]
    ; excluded = []
    }
  |> ok
  |> Schema_json.encode
  |> Schema_json.decode
  |> ok
;;

let item form args = `Assoc [ "form", `String form; "args", `Assoc args ]
let field key value = item ("fields." ^ key) [ "value", value ]

let member label fields =
  item "root.member" [ "fields", `List fields; "label", `String label ]
;;

let decode scope items =
  Document.decode schema (`Assoc [ "scope", `String scope; "items", `List items ])
;;

let render scope items = Result.map Polyglot_native.Render.document (decode scope items)

let structure () =
  let policy = field "import" (item "policy.filter" [ "ref", `String "edge" ]) in
  let fields = [ field "port" (`Int 30); policy ] in
  let doc = decode "root" [ member "a" []; member "b" fields ] |> ok in
  match doc.items with
  | [ { args = [ ("label", Identifier "a"); ("fields", Block { items = []; _ }) ]; _ }
    ; { args =
          [ ("label", Identifier "b")
          ; ("fields", Block { scope; items = [ port; policy ]; _ })
          ]
      ; _
      }
    ] ->
    Alcotest.(check string) "variant" "fields.port" (Schema.form_id scope port.form);
    Alcotest.(check string)
      "nested position"
      "items[1].root.member.fields[1].fields.import"
      policy.at;
    (match port.args, policy.args with
     | ( [ ("value", Integer 30L) ]
       , [ ("value", Variant { args = [ ("ref", Identifier "edge") ]; _ }) ] ) -> ()
     | _ -> Alcotest.fail "lost literal or reference");
    Alcotest.(check string)
      "printer"
      "member a {}\nmember b {port 30;\nimport filter edge;}"
      (Polyglot_native.Render.document doc)
  | _ -> Alcotest.fail "lost an occurrence or an empty block"
;;

let order () =
  let first = member "a_1" [ field "tag" (`String "b"); field "port" (`Int 0) ] in
  let second = member "b" [ field "enable" (`Bool false) ] in
  Alcotest.(check string)
    "nested, interleaved, repeated"
    "member a_1 {tag b;\nport 0;}\nmember b {enable off;}\nmember a_1 {tag b;\nport 0;}"
    (render "root" [ first; second; first ] |> ok);
  Alcotest.(check string)
    "empty block"
    "member _ {}"
    (render "root" [ member "_" [] ] |> ok);
  Alcotest.(check string) "empty scope" "" (render "root" [] |> ok)
;;

let optional () =
  let listen fields = item "fields.listen" (("address", `String "::1") :: fields) in
  let check suffix fields =
    Alcotest.(check string)
      "optional port"
      ("listen ::1" ^ suffix ^ ";")
      (ok (render "fields" [ listen fields ]))
  in
  check "" [];
  check " port 0" [ "port", `Int 0 ];
  check " allow {  }" [ "allow", `List [] ];
  let net = item "match.network" [ "value", `String "192.0.2.0/24" ] in
  check " port 0 allow { 192.0.2.0/24; }" [ "allow", `List [ net ]; "port", `Int 0 ];
  List.iter
    (fun value ->
       Alcotest.(check bool)
         "invalid port"
         true
         (Result.is_error (render "fields" [ listen [ "port", value ] ])))
    [ `Null; `Int 65536; `String "0" ]
;;

let variants () =
  let tag name value = item ("match." ^ name) [ "value", value ] in
  let network ip = tag "network" (`String ip) in
  let render values = render "fields" [ field "accept" (`List values) ] in
  List.iter
    (fun s -> Alcotest.(check bool) s true (Result.is_ok (render [ network s ])))
    [ "::/0"
    ; "fe80::%vlan.7/64"
    ; "fe80::1%1"
    ; "febf::1%uplink"
    ; "2001:db8::%4294967295"
    ; "2001:db8:8000::/33"
    ; "::ffff:192.0.2.0/120"
    ; "192.0.2.128/25"
    ; "0.0.0.0/0"
    ];
  Alcotest.(check string)
    "unambiguous link-local network"
    "accept { fe80::1%uplink/128; };"
    (ok (render [ network "fe80::1%uplink" ]));
  let group = tag "group" (`List [ network "::1/128" ]) in
  Alcotest.(check string)
    "recursive tags"
    "accept { !{ ::1/128; }; 192.0.2.0/24; };"
    (ok (render [ tag "negate" group; network "192.0.2.0/24" ]));
  List.iter
    (fun v ->
       Alcotest.(check bool)
         "invalid nested variant"
         true
         (Result.is_error (render [ tag "negate" v ])))
    [ network "fe80::1%1/64"
    ; network "fe80::1%"
    ; network "fe80::1%4294967296"
    ; network "fe80::1%1.100"
    ; network "fe80::1%-1"
    ; network "2001:db8::%en0"
    ; network "fec0::1%uplink"
    ; network ("fe80::1%" ^ String.make 120 'v')
    ; network "fe80::1%vlan;deny"
    ; network "fe80::1%1%2"
    ; network "192.0.2.1%1"
    ; network "192.0.2.1/24"
    ; network "2001:db8::1/32"
    ; network "::ffff:192.0.2.1/120"
    ; network "2001:db8:8080::/33"
    ; network "::/129"
    ; network "10/8"
    ; network "192.0.2.0/33"
    ; network "192.0.2.1/01"
    ; field "peer" (`String "::")
    ; tag "unknown" (`Int 1)
    ]
;;

let invalid () =
  let bad scope items =
    match render scope items with
    | Error _ -> ()
    | Ok output -> Alcotest.failf "unexpectedly printed %S" output
  in
  let wrong key strings =
    List.iter (fun s -> bad "fields" [ field key (`String s) ]) strings
  in
  wrong "via" [ "192.0.2.1"; "bogus"; "none;"; "fe80::1%2" ];
  wrong "auto" [ "other"; "yes" ];
  List.iter
    (fun (value, text) ->
       Alcotest.(check string) "scalar or keyword" text (ok (render "fields" [ value ])))
    [ field "auto" (`Bool false), "auto no;"
    ; field "auto" (`String "auto"), "auto auto;"
    ; field "via" (`String "*"), "via *;"
    ; field "via" (`String "::1"), "via ::1;"
    ];
  wrong "source" [ ""; "0123456789012"; "a\\"; "a\"b"; "a\nb" ];
  wrong "address" [ "01.1.1.1"; "0.0.0.256"; "127.0"; "127.0.0.-1"; "0x1.2.3.4" ];
  wrong
    "peer"
    [ "001.2.3.4"
    ; "02001:db8::"
    ; "0:00000::"
    ; "1:2:3"
    ; "1::2::3"
    ; ":::1"
    ; "1:2:3:4:5:6:7::8"
    ; "1::12345"
    ; "fe80::1%eth0"
    ; "::ffff:192.0.2.300"
    ; "::1/128"
    ; "2001:db8::1;"
    ];
  List.iter
    (fun ip ->
       Alcotest.(check string)
         "address"
         ("peer " ^ ip ^ ";")
         (ok (render "fields" [ field "peer" (`String ip) ])))
    [ "192.0.2.1"; "::"; "::1"; "2001:DB8::"; "1:2:3:4:5:6:7:8"; "::ffff:192.0.2.1" ];
  wrong "word" [ ""; "two words"; "a\n"; "a;"; "\\n"; "a{" ];
  wrong "tag" [ "c"; "a " ];
  List.iter (fun s -> bad "root" [ member s [] ]) [ ""; "123"; "a\n"; "a:b"; "abcde" ];
  List.iter
    (bad "fields")
    [ [ field "port" (`Float 3.) ]
    ; [ field "enable" (`String "true") ]
    ; [ field "import" (item "policy.filter" [ "ref", `String "bad name" ]) ]
    ; [ field "import" (item "fields.tag" [ "value", `String "a" ]) ]
    ; [ field "port" (`Int 0); field "port" (`Int 0) ]
    ; [ item "fields.word" [ "value", `String "a"; "value", `String "b" ] ]
    ; [ item "fields.word" [ "value", `String "a"; "extra", `Int 0 ] ]
    ; [ item "fields.word" [] ]
    ; [ member "a" [] ]
    ];
  bad "root" [ member "x" [ member "y" [] ] ]
;;

let lexical () =
  let print name value = render "fields" [ field name (`String value) ] in
  let check name arg expected =
    Alcotest.(check string) name (name ^ " " ^ expected ^ ";") (ok (print name arg))
  in
  check "label" "text \"value\"\n" "\"text \\\"value\\\"\n\"";
  check "label" {|\\|} {|"\\"|};
  check "plugin" {| x{body}\} |} {|{ x{body}\} }|};
  check "character" "\n" "\n";
  check "size" "130M" "130M";
  let reject (name, value) =
    Alcotest.(check bool) name true (Result.is_error (print name value))
  in
  List.iter
    reject
    [ "label", {|\|}
    ; "label", {|\"|}
    ; "plugin", "}{"
    ; "plugin", {|\|}
    ; "plugin", "{"
    ; "size", "20M;"
    ; "character", "a"
    ; "size", "ten"
    ]
;;

let ranges =
  let open QCheck2 in
  Test.make
    ~name:"disjoint intervals admit only canonical integers"
    ~count:1000
    ~print:Print.int
    Gen.(oneof [ int_range (-10) 10; int_range 0 65535; int_range 65530 65540 ])
    (fun n ->
       let valid = n = 0 || (n >= 3 && n <= 65535) in
       match render "fields" [ field "port" (`Int n) ] with
       | Ok s -> valid && s = Printf.sprintf "port %d;" n
       | Error _ -> not valid)
;;

let () =
  Alcotest.run
    "native"
    [ ( "values"
      , [ Alcotest.test_case "ordered occurrences" `Quick order
        ; Alcotest.test_case "structured references and presence" `Quick structure
        ; Alcotest.test_case "recursive variants" `Quick variants
        ; Alcotest.test_case "optional values and groups" `Quick optional
        ; Alcotest.test_case "token boundaries" `Quick lexical
        ; Alcotest.test_case "invalid data" `Quick invalid
        ; QCheck_alcotest.to_alcotest ~rand:(Random.State.make [| 42 |]) ranges
        ] )
    ]
;;
