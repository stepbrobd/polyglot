open Polyglot_extracted.Observer

let rec nat = function
  | 0 -> O
  | n when n > 0 -> S (nat (n - 1))
  | _ -> invalid_arg "negative index"
;;

let rec int = function
  | O -> 0
  | S n -> 1 + int n
;;

let machine ?(blocks = [ true; false ]) rows =
  { start = O
  ; blocks
  ; rows = List.map (fun (label, edges) -> nat label, List.map nat edges) rows
  }
;;

let diagonal count =
  let reachable = List.init count nat in
  { reachable; related = List.map (fun q -> q, q) reachable }
;;

let identify_writes count =
  let cert = diagonal count in
  { cert with related = (nat 1, nat 2) :: (nat 2, nat 1) :: cert.related }
;;

let trace m input before after =
  let xs = List.map nat input in
  let grouped = Polyglot_extracted.Grouping.group (block m) xs in
  let result word = Option.map int (observe m word) in
  Alcotest.(check (option int)) "input" (Some before) (result xs);
  Alcotest.(check (option int)) "grouped" (Some after) (result grouped)
;;

let expect label expected m cert = Alcotest.(check bool) label expected (check m cert)

(* two distinct single-use settings, with a shared duplicate rejection state *)
let settings = machine [ 0, [ 1; 2 ]; 1, [ 4; 3 ]; 2, [ 3; 4 ]; 3, [ 4; 4 ]; 4, [ 4; 4 ] ]

let independent () =
  expect "presence bits commute" true settings (diagonal 5);
  trace settings [ 1; 0 ] 3 3;
  trace settings [ 1; 0; 1 ] 4 4;
  trace settings [ 1; 1; 0 ] 4 4
;;

let last_write () =
  let writes = machine [ 0, [ 1; 2 ]; 1, [ 1; 2 ]; 2, [ 1; 2 ] ] in
  expect "different labels" false writes (identify_writes 3);
  trace writes [ 1; 0 ] 1 2;
  let same_value = machine [ 0, [ 1; 2 ]; 1, [ 1; 2 ]; 1, [ 1; 2 ] ] in
  expect "incomplete relation" false same_value (diagonal 3);
  expect "distinct states with equal behavior" true same_value (identify_writes 3);
  trace same_value [ 1; 0 ] 1 1
;;

let same_block () =
  let m =
    machine
      ~blocks:[ true; true; false ]
      [ 0, [ 1; 2; 0 ]; 1, [ 1; 2; 1 ]; 2, [ 1; 2; 2 ] ]
  in
  expect "keep both writes in one block" true m (diagonal 3);
  trace m [ 2; 1; 0 ] 1 1;
  trace m [ 2; 0; 1 ] 2 2
;;

let after_prefix () =
  let m = machine [ 0, [ 1; 1 ]; 0, [ 2; 2 ]; 0, [ 3; 4 ]; 1, [ 3; 4 ]; 2, [ 3; 4 ] ] in
  trace m [ 1; 0 ] 0 0;
  trace m [ 0; 1; 0 ] 1 2;
  expect "swap after the first letter" false m (diagonal 5)
;;

let unreachable () =
  let m = machine [ 0, [ 0; 0 ]; 1, [ 1; 2 ]; 2, [ 1; 2 ] ] in
  expect "unreachable writes" true m (diagonal 1);
  expect "larger candidate includes conflicting writes" false m (diagonal 3);
  trace m [ 1; 0 ] 0 0
;;

let delayed () =
  (* a repeated second letter exposes the previous write *)
  let m = machine [ 0, [ 1; 2 ]; 0, [ 1; 2 ]; 0, [ 1; 3 ]; 1, [ 1; 3 ] ] in
  trace m [ 1; 0 ] 0 0;
  trace m [ 1; 0; 1 ] 0 1;
  expect "relation fails under a suffix" false m (identify_writes 4)
;;

let malformed () =
  let singleton = diagonal 1 in
  let bad label m =
    expect label false m singleton;
    Alcotest.(check (option int)) label None (Option.map int (observe m []))
  in
  bad "empty table" (machine []);
  bad "missing transition" (machine [ 0, [ 0 ] ]);
  bad "extra transition" (machine [ 0, [ 0; 0; 0 ] ]);
  bad "bad target in unreachable row" (machine [ 0, [ 0; 0 ]; 1, [ 2; 1 ] ]);
  bad "bad start" { settings with start = nat 5 };
  Alcotest.(check (option int))
    "unknown letter"
    None
    (Option.map int (observe settings [ nat 2 ]))
;;

let invalid_certificate () =
  let cert = diagonal 5 in
  expect "missing start" false settings (diagonal 0);
  expect "missing successors" false settings (diagonal 1);
  expect "unknown state" false settings (diagonal 6);
  expect
    "unknown pair"
    false
    settings
    { cert with related = (nat 5, nat 5) :: cert.related }
;;

let () =
  Alcotest.run
    "observer"
    [ ( "order"
      , [ Alcotest.test_case "independent settings" `Quick independent
        ; Alcotest.test_case "last write" `Quick last_write
        ; Alcotest.test_case "same-block order" `Quick same_block
        ; Alcotest.test_case "swap after a prefix" `Quick after_prefix
        ; Alcotest.test_case "unreachable states" `Quick unreachable
        ; Alcotest.test_case "delayed observation" `Quick delayed
        ] )
    ; ( "validation"
      , [ Alcotest.test_case "malformed machine or input" `Quick malformed
        ; Alcotest.test_case "invalid certificate" `Quick invalid_certificate
        ] )
    ]
;;
