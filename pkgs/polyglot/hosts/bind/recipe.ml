open Polyglot
open Schema

let check_version version =
  match String.split_on_char '.' version with
  | [ "9"; "20"; patch ] when String.for_all Char.Ascii.is_digit patch -> ()
  | _ -> Source.fail "configure.ac: expected a BIND 9.20 release, got %s" version
;;

let reason = function
  | "notconfigured" -> "not configured"
  | "testonly" -> "test only"
  | flag -> flag
;;

let select
      ~docs
      ~ports:(ports, evidence)
      scope
      ((row : Export.shape Export.row), (descriptor : Discovery.descriptor))
  =
  let id = Export.id scope in
  let name = row.name in
  let stale expected =
    Source.fail
      "%s:%d: expected %s.%s %s, got %s"
      row.origin.path
      row.origin.line
      id
      name
      expected
      row.text
  in
  let exclude reason =
    Either.Right { scope = id; name; origin = row.origin; reason; count = 1 }
  in
  let cardinality = if List.mem "multi" descriptor.flags then Many else Optional in
  let exported = List.filter (( <> ) "not configured") row.flags in
  let make ?review ?(extra = []) args pieces =
    let expected = if cardinality = Many then [ "may occur multiple times" ] else [] in
    if exported <> expected then stale "without additional export flags";
    Either.Left
      (form
         ?review
         ~cardinality
         ?docs:(docs name)
         ~origins:(row.origin :: extra)
         name
         args
         ((Literal (name ^ " ") :: pieces) @ [ Literal ";" ]))
  in
  let scalar ?review ?extra kind =
    make ?review ?extra [ "value", kind ] [ Argument "value" ]
  in
  let open Discovery in
  match scope, name, descriptor.codec, descriptor.flags, row.body with
  | Zone kind, "type", Enum values, [], [ Atom atom ]
    when atom = kind && List.mem kind values -> exclude "scope discriminator"
  | Zone _, "type", _, _, _ -> stale "with a zone discriminator"
  | ( (Options | View)
    , "check-names"
    , Tuple [ ("type", Enum types); ("mode", Enum modes) ]
    , [ "multi" ]
    , [ Choices classes; Choices policies ] )
    when types = classes
         && modes = policies
         && List.mem "response" classes
         && List.mem "warn" policies ->
    make
      ~review:
        "The first choice is the class and the second is the policy. BIND checks class \
         combinations."
      [ "class", Enum classes; "policy", Enum policies ]
      [ Argument "class"; Literal " "; Argument "policy" ]
  | (Options | View), "check-names", _, _, _ ->
    stale "with repeated class and policy choice groups in that order"
  | (Options | View), "disable-empty-zone", String, [ "multi" ], [ Atom "<string>" ] ->
    scalar ~review:"Restrict each string to one unquoted word." Word
  | (Options | View), "disable-empty-zone", _, _, _ -> stale "with repeated strings"
  | _, _, codec, flags, body ->
    (match List.filter (( <> ) "multi") flags with
     | _ :: _ as flags -> exclude (String.concat ", " (List.map reason flags))
     | [] ->
       let port = scope = Options && List.mem name ports in
       (match codec, body with
        | Uint32, [ Atom "<integer>" ] when port && cardinality = Optional ->
          scalar
            ~review:"check_port rejects values at or above UINT16_MAX in global options."
            ~extra:evidence
            (Integer [ 0L, 65534L ])
        | _ when port -> stale "with one unsigned integer port"
        | Uint32, [ Atom "<integer>" ] -> scalar (Integer [ 0L, 4294967295L ])
        | Boolean, [ Atom "<boolean>" ] ->
          scalar
            ~review:"Use yes and no as canonical Boolean spellings."
            (Boolean { yes = "yes"; no = "no" })
        | Enum values, [ Choices choices ]
          when List.sort compare values = List.sort compare choices ->
          scalar (Enum values)
        | (Tuple _ | Map | List _ | Aml), _ -> exclude "unsupported syntax"
        | Other _, _ when List.mem Export.Complex body -> exclude "unsupported syntax"
        | (Other _ | String | Quoted), _ -> exclude "unsupported descriptor"
        | _ -> stale "to match its configured scalar descriptor"))
;;

let project ~docs ~ports scope rows =
  let id = Export.id scope in
  let forms, excluded = List.partition_map (select ~docs ~ports scope) rows in
  if scope = Options && not (List.exists (fun (f : form) -> f.name = "port") forms)
  then Source.fail "missing required options.port descriptor";
  { id; forms }, excluded
;;
