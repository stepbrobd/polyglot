let group = Polyglot_extracted.Grouping.group

let bind_response () =
  let warn = "check-names response warn;" in
  let fail = "check-names response fail;" in
  let recursion = "recursion no;" in
  let group_by_name = group (String.starts_with ~prefix:"check-names ") in
  List.iter
    (fun (first, second) ->
       Alcotest.(check (list string))
         "both policies in input order"
         [ first; second; recursion ]
         (group_by_name [ first; recursion; second ]))
    [ warn, fail; fail, warn; warn, warn ]
;;

let last_write_wins () =
  let observe = List.fold_left (fun _ value -> Some value) None in
  let input = [ false; true ] in
  let check = Alcotest.(check (option bool)) in
  check "input" (Some true) (observe input);
  check "grouped" (Some false) (observe (group Fun.id input))
;;

let stable =
  let open QCheck2 in
  Test.make
    ~name:"agrees with stable sort"
    ~count:1000
    ~print:Print.(list (pair bool int))
    Gen.(list_small (pair bool (int_range 0 7)))
    (fun xs ->
       let compare (x, _) (y, _) = Bool.compare y x in
       group fst xs = List.stable_sort compare xs)
;;

let () =
  let rand = Random.State.make [| 20261227 |] in
  Alcotest.run
    "extraction"
    [ ( "grouping"
      , [ Alcotest.test_case "BIND repeated response policies" `Quick bind_response
        ; Alcotest.test_case "last write wins depends on order" `Quick last_write_wins
        ; QCheck_alcotest.to_alcotest ~rand ~speed_level:`Quick stable
        ] )
    ]
;;
