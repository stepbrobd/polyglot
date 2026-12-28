open Polyglot
open Polyglot_bison
open Schema

let uint = 4294967295L
let second = 1000000L

(* the timeout is stored in whole seconds, so this bounds every duration *)
let limit = Int64.mul uint second

(* another conversion remains available through the expression tree *)
let units build =
  let unit (r : Grammar.rule) =
    match r.rhs, Limits.scale build r with
    | [ "expr"; token ], Some (scale, origins)
      when Build.is_keyword build token && scale > 0L && scale <= uint ->
      let name, at = Build.keyword build token in
      Some (name, scale, Build.checked build r :: at :: origins)
    | _ -> None
  in
  List.filter_map unit (Build.branches build "expr_us")
;;

let derive build ~integer read =
  let units = units build in
  let stored rule slot =
    match Limits.stored build rule slot with
    | Some ([ (lo, hi) ], at) -> Some (max 0L lo, min limit hi, at)
    | _ -> None
  in
  let gc = Build.find build "table_opt" "GC PERIOD expr_us" in
  let scope ?(origins = []) id minimum maximum =
    let branch (name, scale, at) =
      let kind, extra = integer [ minimum, min uint (Int64.div maximum scale) ] in
      form
        ~origins:(at @ origins @ extra)
        name
        [ "value", kind ]
        [ Argument "value"; Literal (" " ^ name) ]
    in
    let expression =
      form
        ~origins:
          (List.map (fun (r : Grammar.rule) -> r.origin) (Build.branches build "expr_us"))
        ~review:
          (Printf.sprintf
             "BIRD evaluates this expression. Keep the result between %Ld and %Ld \
              microseconds."
             minimum
             maximum)
        "expression"
        [ "value", Syntax "expr_us" ]
        [ Argument "value" ]
    in
    { id; forms = List.map branch units @ [ expression ] }
  in
  let period =
    match stored gc 3 with
    | Some (lower, bound, _) when bound < uint ->
      [ scope ~origins:[ gc.origin ] "duration.gc" lower bound ]
    | _ -> []
  in
  (* an unrecognized action keeps the operand tree and claims no bound *)
  let timer rule slot =
    match stored rule slot with
    | Some (_, _, at) when rule = gc && period <> [] -> Variant "duration.gc", at
    | _ when rule = gc -> Syntax "expr_us", [ rule.origin ]
    | Some (0L, bound, at) when bound = limit -> Variant "duration", at
    | Some (0L, bound, at) when bound = uint -> Variant "duration.microseconds", at
    | _ -> Syntax "expr_us", [ rule.origin ]
  in
  ( [ scope "duration" 0L limit; scope "duration.microseconds" 0L uint ] @ period
  , function
    | "expr_us" -> Some timer
    | name -> read name )
;;
