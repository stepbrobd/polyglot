open Polyglot_extracted.Flow

let check_body =
  check String.equal [ "base_med"; "link_cost"; "total_med" ] [ "base_med"; "link_cost" ]
;;

let expect label expected code = Alcotest.(check bool) label expected (check_body code)

let adjusted_med () =
  let sum = Assign ("total_med", [ "base_med"; "link_cost" ]) in
  (* bgp_med is a route attribute and contributes no local operand *)
  let add_med = Assign ("total_med", [ "total_med" ]) in
  let divide = Stop [ "total_med" ] in
  expect "sum, add MED, divide" true [ sum; add_med; divide ];
  expect "use before initialization" false [ add_med; sum; divide ];
  expect "self assignment" false [ add_med; divide ];
  expect "missing assignment" false [ divide ]
;;

let names () =
  expect
    "literal initializer"
    true
    [ Assign ("total_med", []); Perform [ "total_med" ]; Stop [] ];
  expect "uninitialized effect" false [ Perform [ "total_med" ]; Stop [] ];
  expect "unknown destination" false [ Assign ("other", [ "base_med" ]); Stop [] ];
  expect "one unknown operand" false [ Stop [ "base_med"; "other" ] ];
  Alcotest.(check bool)
    "initial store contains an undeclared name"
    false
    (check String.equal [ "x" ] [ "other" ] [ Stop [] ])
;;

let terminal () =
  expect "empty function" false [];
  expect "missing return" false [ Assign ("total_med", [ "base_med" ]) ];
  expect "unreachable assignment" false [ Stop [ "base_med" ]; Assign ("total_med", []) ];
  expect "second return" false [ Stop []; Stop [] ];
  expect "immediate return" true [ Stop [ "link_cost"; "base_med"; "link_cost" ] ]
;;

let () =
  let case label = Alcotest.test_case label `Quick in
  Alcotest.run
    "flow"
    [ ( "straight-line"
      , [ case "adjusted MED" adjusted_med
        ; case "names" names
        ; case "termination" terminal
        ] )
    ]
;;
