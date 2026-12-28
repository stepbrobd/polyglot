open Polyglot
open Polyglot_bison

type part =
  | Child of string
  | Punctuation of char

type t =
  { branch : Grammar.alternative
  ; tokens : string list
  ; body : (int * part) list
  }

let arguments directive =
  List.filter_map
    (function
      | slot, Child symbol -> Some (slot, symbol)
      | _, Punctuation _ -> None)
    directive.body
;;

let derive (build : Build.t) =
  let module Names = Set.Make (String) in
  let symbols =
    List.fold_left
      (fun names ((r : Grammar.rule), active) ->
         if active then Names.add r.lhs names else names)
      Names.empty
      build.rules
  in
  let keyword (_, name) = List.exists (fun (t, _, _) -> t = name) build.keywords in
  let rec body acc = function
    | [] -> Some (List.rev acc)
    | (slot, name) :: rest ->
      let next part = body ((slot, part) :: acc) rest in
      if Names.mem name symbols
      then next (Child name)
      else if String.length name = 3 && name.[0] = '\'' && name.[2] = '\''
      then next (Punctuation name.[1])
      else None
  in
  let field ({ Grammar.rule; active; _ } as branch) =
    (* midrule actions consume Bison positions but have no surface spelling *)
    let syntax =
      List.mapi (fun i s -> i + 1, s) rule.rhs |> List.filter (fun (_, s) -> s <> "$@")
    in
    match syntax, List.rev syntax with
    | (_, self) :: tail, (_, "';'") :: _ when active && self = rule.lhs ->
      let tokens = List.take_while keyword tail |> List.map snd in
      if tokens = []
      then None
      else
        Option.map
          (fun body -> { branch; tokens; body })
          (body [] (List.drop (List.length tokens) tail))
    | _ -> None
  in
  Grammar.alternatives build.rules |> List.filter_map field
;;

let pieces build directive ~name =
  let words = List.map (fun t -> fst (Build.keyword build t)) directive.tokens in
  let rec emit literal = function
    | [] -> [ Schema.Literal literal ]
    | (_, Punctuation ch) :: rest -> emit (literal ^ String.make 1 ch) rest
    | (slot, Child symbol) :: rest ->
      Schema.Literal (literal ^ " ") :: Argument (name slot symbol) :: emit "" rest
  in
  emit (String.concat " " words) directive.body
;;
