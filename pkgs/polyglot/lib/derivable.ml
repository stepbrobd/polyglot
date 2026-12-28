module Names = Set.Make (String)

let trim ~starts ~lexical rows =
  let module P = Polyglot_extracted.Derivation in
  let index = P.{ seed = Names.of_list; add = Names.add; has = Fun.flip Names.mem } in
  match P.trim index lexical rows starts with
  | Some kept -> kept
  | None -> Source.fail "grammar closure did not converge"
;;

let select ~start ~terminal shape rules =
  let module P = Polyglot_extracted.Derivation in
  let symbol key = if terminal key then P.Fixed key else P.Slot key in
  let row tag =
    let lhs, rhs = shape tag in
    P.{ lhs; tag; body = List.map symbol rhs }
  in
  trim ~starts:[ start ] ~lexical:(Fun.const false) (List.map row rules)
  |> List.map (fun p -> p.P.tag)
;;
