open Polyglot
open Polyglot_bison
open Schema

let uint = 4294967295L
let second = 1000000L

(* the timeout is stored in whole seconds, so this bounds every duration *)
let limit = Int64.mul uint second

(* a uint expression is scaled in btime before the enclosing action stores it *)
let units source build =
  let unit (r : Grammar.rule) =
    match r.rhs with
    | [ "expr"; token ] when Build.is_keyword build token -> Some (r, token)
    | _ -> None
  in
  let rules = List.filter_map unit (Build.branches build "expr_us") in
  let names = List.map (fun (_, token) -> token ^ "_") rules in
  let macro =
    Registration.macros source "lib/birdlib.h" (String.concat "|" ("TO_S" :: names))
  in
  let scale = Re.Perl.compile_pat {|^\*\(btime\)([1-9]\d{0,9})$|} in
  let derive ((r : Grammar.rule), token) =
    let name, at = Build.keyword build token in
    let code, definition = macro (token ^ "_") in
    let scale =
      match Re.exec_opt scale (Build.compact code) with
      | Some m -> Int64.of_string (Re.Group.get m 1)
      | None -> Source.fail "unknown BIRD time scale for %s" name
    in
    let expected = [ "s", second; "ms", 1000L; "us", 1L ] in
    if
      Option.exists (( <> ) scale) (List.assoc_opt name expected)
      || Build.code r <> "$$=$1" ^ token ^ "_;"
    then Source.fail "unexpected BIRD time conversion for %s" name;
    name, scale, Build.checked build r :: at :: definition :: Registration.btime source
  in
  let divisor, at = macro "TO_S" in
  if Build.compact divisor <> "/1000000" then Source.fail "unexpected BIRD TO_S divisor";
  List.map derive rules, at
;;

(* the largest number of microseconds that an action stores without loss *)
let maximum source divisor rule slot =
  let arg = "$" ^ string_of_int slot in
  let guard =
    Re.Perl.compile_pat ({|^if\(\|} ^ arg ^ {|>([1-9]\d{0,9})S_\)cf_error\(\);$|})
  in
  let stored path structure field value rest =
    let capacity, at = Limits.capacity source ~path ~structure field in
    match Re.exec_opt guard rest with
    | None when rest = "" && value = arg -> Some (capacity, at)
    | None when rest = "" && value = "(" ^ arg ^ "+999999)TO_S" && capacity = uint ->
      Some (limit, divisor :: at)
    | Some m when value = "(uint)" ^ arg ->
      let bound = Int64.mul second (Int64.of_string (Re.Group.get m 1)) in
      if bound < min uint capacity then Some (bound, at) else None
    | _ -> None
  in
  match Scalars.write rule with
  | Some ("new_config", field, value, rest) ->
    stored "conf/conf.h" "config" field value rest
  | Some ("this_table", field, value, rest) ->
    stored "nest/route.h" "rtable_config" field value rest
  | _ -> None
;;

let derive source build ~integer read =
  let units, divisor = units source build in
  let maximum = maximum source divisor in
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
  (* the scheduler takes a remainder modulo the period *)
  let period =
    maximum gc 3
    |> Option.map (fun (bound, _) ->
      let scheduling =
        Evidence.excerpt
          source
          "nest/rt-table.c"
          {|btime gc_period = tab->config->gc_period;
        gc_period = (gc_period / 2) + (random_u32() % (uint) gc_period);|}
      in
      scope ~origins:[ gc.origin; scheduling ] "duration.gc" 1L bound)
    |> Option.to_list
  in
  (* an unrecognized action keeps the operand tree and claims no bound *)
  let timer rule slot =
    match maximum rule slot with
    | Some (_, at) when rule = gc -> Variant "duration.gc", at
    | Some (bound, at) when bound >= limit -> Variant "duration", at
    | Some (bound, at) when bound = uint -> Variant "duration.microseconds", at
    | _ -> Syntax "expr_us", [ rule.origin ]
  in
  ( [ scope "duration" 0L limit; scope "duration.microseconds" 0L uint ] @ period
  , function
    | "expr_us" -> Some timer
    | name -> read name )
;;
