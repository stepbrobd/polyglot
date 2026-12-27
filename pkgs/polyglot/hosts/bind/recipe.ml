open Polyglot
open Schema

let version = "9.20.32"

let source_version source =
  let path = "configure.ac" in
  let markers =
    Source.read source path
    |> String.split_on_char '\n'
    |> List.filter (String.starts_with ~prefix:"m4_define([bind_VERSION_")
  in
  let component name line =
    let prefix = "m4_define([bind_VERSION_" ^ name ^ "], " in
    let suffix = ")dnl" in
    if not (String.starts_with ~prefix line && String.ends_with ~suffix line)
    then Source.fail "%s: expected BIND version component %s" path name;
    let offset = String.length prefix in
    let part =
      String.sub line offset (String.length line - offset - String.length suffix)
    in
    if name <> "EXTRA" && (part = "" || not (String.for_all Char.Ascii.is_digit part))
    then Source.fail "%s: invalid BIND version component %s" path name;
    part
  in
  match markers with
  | [ major; minor; patch; extra ] ->
    String.concat
      "."
      [ component "MAJOR" major; component "MINOR" minor; component "PATCH" patch ]
    ^ component "EXTRA" extra
  | _ -> Source.fail "%s: expected four BIND version markers" path
;;

let check_version source =
  let actual = source_version source in
  if version <> actual
  then Source.fail "configure.ac: expected BIND %s release markers, got %s" version actual
;;

(* the digest covers both the inequality and its call under optlevel_options *)
let check_port source =
  let path = "lib/isccfg/check.c" in
  let digest = Source.digest (Source.read source path) in
  if digest <> "35f70d2e50c17238701b346b9675685e97c74b91333eeca9779679ec04599c01"
  then
    Source.fail
      "%s:1234: stale options.port range assertion for BIND %s, observed digest %s"
      path
      version
      digest;
  [ origin ~last:1253 path 1234; origin ~last:1332 path 1328 ]
;;

type rule =
  | Recursion
  | Policy
  | Class_policy
  | Zone_name
  | Port

(* list order defines the emission order for named settings *)
let rules = function
  | Export.Options ->
    [ "check-mx", Policy
    ; "check-names", Class_policy
    ; "disable-empty-zone", Zone_name
    ; "port", Port
    ; "recursion", Recursion
    ]
  | Primary_zone -> [ "check-names", Policy ]
;;

let select ~docs ~port scope rows (name, rule) =
  let row = Export.find scope name rows in
  let stale expected =
    Source.fail
      "%s:%d: expected %s.%s %s, got %s"
      row.origin.path
      row.origin.line
      (Export.id scope)
      name
      expected
      row.text
  in
  let cardinality =
    match rule, row.flags with
    | (Class_policy | Zone_name), [ "may occur multiple times" ] -> Many
    | (Class_policy | Zone_name), _ -> stale "with only the repetition flag"
    | _, [] -> Optional
    | _ -> stale "without flags"
  in
  let docs = Manual.find ~version docs name in
  let make ?review ?(extra = []) args pieces =
    form
      ?review
      ~cardinality
      ~docs
      ~origins:(row.origin :: extra)
      name
      args
      ((Literal (name ^ " ") :: pieces) @ [ Literal ";" ])
  in
  let scalar ?review ?extra kind =
    make ?review ?extra [ "value", kind ] [ Argument "value" ]
  in
  match rule, row.body with
  | Recursion, [ Atom "<boolean>" ] ->
    scalar
      ~review:"Use yes and no as canonical Boolean spellings."
      (Boolean { yes = "yes"; no = "no" })
  | Policy, [ Choices values ] -> scalar (Enum values)
  | Zone_name, [ Atom "<string>" ] ->
    scalar ~review:"Restrict each string to one unquoted word." Word
  | Port, [ Atom "<integer>" ] ->
    scalar
      ~review:"check_port rejects values at or above UINT16_MAX in global options."
      ~extra:port
      (Integer [ 0L, 65534L ])
  | Class_policy, [ Choices classes; Choices policies ]
    when List.mem "response" classes && List.mem "warn" policies ->
    make
      ~review:
        "The first choice is the class and the second is the policy. BIND checks class \
         combinations."
      [ "class", Enum classes; "policy", Enum policies ]
      [ Argument "class"; Literal " "; Argument "policy" ]
  | Recursion, _ -> stale "<boolean>"
  | Policy, _ -> stale "with one literal choice group"
  | Zone_name, _ -> stale "<string>"
  | Port, _ -> stale "<integer>"
  | Class_policy, _ -> stale "with class and policy choice groups in that order"
;;

let project ~docs ~port scope rows =
  let id = Export.id scope in
  let rules = rules scope in
  let forms = List.map (select ~docs ~port scope rows) rules in
  let exclude (row : Export.shape Export.row) =
    if List.mem_assoc row.name rules
    then None
    else (
      let reason =
        match List.filter (( <> ) "may occur multiple times") row.flags with
        | _ :: _ as flags -> String.concat ", " flags
        | [] when scope = Primary_zone && row.name = "type" -> "scope discriminator"
        | [] when List.mem Export.Complex row.body -> "unsupported syntax"
        | [] -> "outside recipe"
      in
      Some { scope = id; name = row.name; origin = row.origin; reason; count = 1 })
  in
  { id; view = Named; forms }, List.filter_map exclude rows
;;
