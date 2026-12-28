module Names = Set.Make (String)

let trim ~starts ~lexical rows =
  let module P = Polyglot_extracted.Derivation in
  let index = P.{ seed = Names.of_list; add = Names.add; has = Fun.flip Names.mem } in
  match P.trim index lexical rows starts with
  | Some kept -> kept
  | None -> Source.fail "grammar closure did not converge"
;;
