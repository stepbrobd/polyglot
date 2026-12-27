open Polyglot_extracted.Flow

let check_body = check String.equal [ "a"; "b"; "c" ] [ "a"; "b" ]
let expect label expected code = Alcotest.(check bool) label expected (check_body code)

let meow () =
  let sum = Assign ("c", [ "a"; "b" ]) in
  (* bgp_med is a route attribute and contributes no local operand *)
  let add_med = Assign ("c", [ "c" ]) in
  let divide = Stop [ "c" ] in
  expect "sum, add MED, divide" true [ sum; add_med; divide ];
  expect "use before initialization" false [ add_med; sum; divide ];
  expect "self assignment" false [ add_med; divide ];
  expect "missing assignment" false [ divide ]
;;

let names () =
  expect "literal initializer" true [ Assign ("c", []); Perform [ "c" ]; Stop [] ];
  expect "uninitialized effect" false [ Perform [ "c" ]; Stop [] ];
  expect "unknown destination" false [ Assign ("other", [ "a" ]); Stop [] ];
  expect "one unknown operand" false [ Stop [ "a"; "other" ] ];
  Alcotest.(check bool)
    "initial store contains an undeclared name"
    false
    (check String.equal [ "x" ] [ "other" ] [ Stop [] ])
;;

let terminal () =
  expect "empty function" false [];
  expect "missing return" false [ Assign ("c", [ "a" ]) ];
  expect "unreachable assignment" false [ Stop [ "a" ]; Assign ("c", []) ];
  expect "second return" false [ Stop []; Stop [] ];
  expect "immediate return" true [ Stop [ "b"; "a"; "b" ] ]
;;

let () =
  let case label = Alcotest.test_case label `Quick in
  Alcotest.run
    "flow"
    [ ( "straight-line"
      , [ case "meow" meow; case "names" names; case "termination" terminal ] )
    ]
;;
