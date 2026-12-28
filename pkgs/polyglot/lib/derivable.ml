module Names = Set.Make (String)
module Edges = Map.Make (String)

(* A symbol is productive when it derives a finite word, possibly empty. *)
let productive ~terminal rules =
  let rec close seen =
    let add acc (lhs, rhs) =
      let finite k = terminal k || Names.mem k acc in
      if List.for_all finite rhs then Names.add lhs acc else acc
    in
    let next = List.fold_left add seen rules in
    if Names.equal next seen then fun k -> terminal k || Names.mem k seen else close next
  in
  close Names.empty
;;

let reachable ~starts rules =
  let add edges (lhs, rhs) =
    Edges.update
      lhs
      (fun xs -> Some (List.rev_append rhs (Option.value ~default:[] xs)))
      edges
  in
  let edges = List.fold_left add Edges.empty rules in
  let rec visit seen = function
    | [] -> fun k -> Names.mem k seen
    | k :: rest when Names.mem k seen -> visit seen rest
    | k :: rest ->
      let next = Option.value ~default:[] (Edges.find_opt k edges) in
      visit (Names.add k seen) (List.rev_append next rest)
  in
  visit Names.empty starts
;;
