let valid = Polyglot_extracted.Schedule.check String.equal

let occurrences () =
  let check = Alcotest.(check bool) in
  let declared = [ "links"; "transit4" ] in
  check "empty" true (valid [] [] []);
  check "independent" true (valid declared [] (List.rev declared));
  check "missing" false (valid declared [] [ "links" ]);
  check "extra" false (valid declared [] ("cost" :: declared));
  check "repeated" false (valid declared [] [ "links"; "links" ]);
  let duplicate = "links" :: declared in
  check "ambiguous identity" false (valid duplicate [] duplicate)
;;

let order () =
  let check = Alcotest.(check bool) in
  let declared = [ "adjusted_med"; "set_med"; "transit4"; "links" ] in
  let chain = [ "adjusted_med"; "set_med"; "transit4" ] in
  let proposed = [ "adjusted_med"; "links"; "set_med"; "transit4" ] in
  check "interleaved" true (valid declared [ chain ] proposed);
  check "reversed" false (valid declared [ chain ] (List.rev proposed));
  check "unresolved" false (valid declared [ [ "unknown"; "transit4" ] ] proposed);
  check "cycle" false (valid declared [ chain; [ "transit4"; "adjusted_med" ] ] proposed);
  check "strict self edge" false (valid declared [ [ "links"; "links" ] ] proposed)
;;

let () =
  let case name = Alcotest.test_case name `Quick in
  Alcotest.run
    "schedule"
    [ "declarations", [ case "exactly once" occurrences; case "relative order" order ] ]
;;
