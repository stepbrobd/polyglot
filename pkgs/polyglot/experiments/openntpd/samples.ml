let node tag children : Polyglot.Json.t = `Assoc [ tag, `List children ]
let empty = node "" []
let string s = `String ("\"" ^ s ^ "\"")
let addr s = node "STRING" [ string s ]
let line before main = node "grammar main '\\n'" [ before; main ]
let file = List.fold_left line empty

let opts name = function
  | [] -> empty
  | x :: xs ->
    let one = name ^ "_opt" in
    let many = name ^ "_opts_l" in
    let add before item = node (many ^ " " ^ one) [ before; item ] in
    node ("$@ " ^ many) [ List.fold_left add (node one [ x ]) xs ]
;;

let number kind n =
  node kind [ node (String.uppercase_ascii kind ^ " NUMBER") [ `String n ] ]
;;

let weight = number "weight"
let trusted = node "trusted" [ node "TRUSTED" [] ]
let refid s = node "refid" [ node "REFID STRING" [ string s ] ]
let query s = node "QUERY FROM STRING" [ s ]

let listen xs =
  node "LISTEN ON address listen_opts" [ addr "127.0.0.1"; opts "listen" xs ]
;;

let server xs = node "SERVER address server_opts" [ addr "192.0.2.1"; opts "server" xs ]
let sensor xs = node "SENSOR STRING sensor_opts" [ string "*"; opts "sensor" xs ]
let url = addr "https://192.0.2.10/time"

let constraint_ ip =
  let urls = node "urllist address" [ node "url" [ url ]; addr ip ] in
  node "CONSTRAINT FROM urllist" [ urls ]
;;

let mixed =
  List.fold_left
    line
    (node "grammar '\\n'" [ empty ])
    [ listen []
    ; listen [ number "rtable" "1"; number "rtable" "2" ]
    ; query (string "192.0.2.2")
    ; server []
    ; query (string "2001:db8::1")
    ; node
        "SERVERS address server_opts"
        [ addr "2001:db8::2"; opts "server" [ trusted; weight "5" ] ]
    ; node "CONSTRAINTS FROM url" [ url ]
    ; constraint_ "192.0.2.3"
    ; sensor []
    ; sensor
        [ number "correction" "-127000000"
        ; refid "GPS"
        ; number "stratum" "15"
        ; weight "10"
        ; trusted
        ]
    ]
;;

let accepted =
  [ empty; mixed; file [ query (string "::1"); server [ weight "1"; weight "10" ] ] ]
  @ List.init 10 (fun i -> file [ server [ weight (string_of_int (i + 1)) ] ])
;;

let deferred =
  List.map
    (fun entry -> file [ entry ])
    [ server [ weight "0" ]
    ; server [ weight "11" ]
    ; query (string "999.0.2.1")
    ; sensor [ number "stratum" "16" ]
    ; sensor [ number "correction" "-127000001" ]
    ; sensor [ refid "ABCDE" ]
    ; constraint_ "example.invalid"
    ]
;;

let invalid =
  [ node "grammar error '\\n'" [ empty ]
  ; node "grammar main '\\n'" [ empty ]
  ; file [ query (`String "server") ]
  ; file [ query (string "a\nserver") ]
  ; file [ query (string "x\" trusted \"") ]
  ; file [ query (string (String.make 256 'x')) ]
  ; file [ server [ weight "2 trusted" ] ]
  ; file [ server [ weight "1000000000000000000" ] ]
  ; file [ server [ number "stratum" "1" ] ]
  ]
;;
