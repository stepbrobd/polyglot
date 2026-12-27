let rec sequences depth =
  if depth = 0
  then [ [] ]
  else
    []
    :: List.concat_map
         (fun rest -> [ "class" :: rest; "policy" :: rest; "other" :: rest ])
         (sequences (depth - 1))
;;

let check args slots =
  let sorted = List.sort String.compare in
  let actual = Polyglot_extracted.Template.complete String.equal args slots in
  if actual <> (sorted args = sorted slots)
  then
    failwith
      (Printf.sprintf
         "Template mismatch for args [%s] and slots [%s]"
         (String.concat ", " args)
         (String.concat ", " slots))
;;

let () =
  let cases = sequences 4 in
  List.iter (fun args -> List.iter (check args) cases) cases
;;
