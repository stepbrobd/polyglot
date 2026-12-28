open Polyglot_bison

(* follow alternatives factored into helper nonterminals, retaining the witness path *)
let alternatives build start =
  let rec visit seen parents lhs =
    if List.mem lhs seen
    then []
    else
      Build.branches build lhs
      |> List.concat_map (fun rule ->
        let origins = Build.checked build rule :: parents in
        match rule.rhs, rule.action with
        | [ child ], None when not (Build.is_keyword build child) ->
          visit (lhs :: seen) origins child
        | _ -> [ rule, origins ])
  in
  visit [] [] start
;;
