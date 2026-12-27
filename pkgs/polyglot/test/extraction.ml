let () =
  let group = Polyglot.Grouping.group (fun x -> x mod 2 = 0) in
  let input = [ 1; 2; 3; 2; 4 ] in
  if group input <> [ 2; 2; 4; 1; 3 ]
  then failwith "Grouping changed order or multiplicity"
;;
