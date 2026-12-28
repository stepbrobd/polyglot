open Printf
open Polyglot

type outcome =
  | Accept
  | Reject of string
  | Restricted of string

(* the checked literal range excludes these four inputs in every BGP context *)
let bird context clause =
  match clause, context with
  | "hold time 1;", _ -> Restricted "Hold time must be in range"
  | "keepalive time 0;", _ -> Restricted "Keepalive time must be in range"
  | "multihop 0;", _ -> Restricted "Multihop must be in range"
  | "dynamic name digits 30;", _ -> Restricted "Dynamic name digits must be at most"
  | _, "template" -> Accept
  | "interface \"uplink\";", "internal" -> Reject "cannot be bound to interface"
  | "onlink on;", "internal" -> Reject "cannot be configured onlink"
  | "onlink on;", "external" -> Reject "must have interface configured"
  | "rr client on;", "external" -> Reject "Only internal neighbor"
  | "rs client on;", "internal" -> Reject "Only external neighbor"
  | "confederation member on;", _ -> Reject "Confederation ID must be set"
  | "strict bind on;", _ -> Reject "must be configured for strict bind"
  | ("send hold time 30;" | "send hold time 3;" | "send hold time 1;"), _ ->
    Reject "Send hold time must be zero or at least hold time"
  | "check link on;", "internal" -> Reject "cannot depend on link state"
  | "bfd on;", "internal" -> Reject "requires specified local address"
  | "enforce first as on;", "internal" -> Reject "Enforce first AS"
  | "require roles on;", _ -> Reject "Local role must be set"
  | clause, "internal" when String.starts_with ~prefix:"local role " clause ->
    Reject "Local role cannot be set on IBGP sessions"
  | "authentication md5;", _ -> Reject "MD5"
  | "authentication ao;", _ -> Reject "AO"
  | _ -> Accept
;;

let bind scope field value =
  match scope, field, value with
  | _, "forward", _ -> Reject "no matching 'forwarders' statement"
  | "zone.primary", "sig-signing-type", _ -> Reject "out of range"
  | "options", "fstrm-set-input-queue-size", `Int (30 | 3) -> Reject "not a power-of-2"
  | "options", "fstrm-set-input-queue-size", _
  | "options", "fstrm-set-buffer-hint", _
  | "options", "fstrm-set-flush-timeout", `Int 0
  | "options", "fstrm-set-output-notify-threshold", `Int 0
  | "options", "fstrm-set-output-queue-size", `Int (0 | 1)
  | "options", "max-query-restarts", `Int 0
  | "options", "max-rsa-exponent-size", `Int (30 | 3 | 1) -> Reject "out of range"
  | ( "options"
    , ("max-refresh-time" | "max-retry-time" | "min-refresh-time" | "min-retry-time")
    , `Int 0 ) -> Reject "must not be zero"
  | _ -> Accept
;;

let bgp_header = function
  | "template" -> "template bgp upstream {"
  | ("internal" | "external") as context ->
    sprintf
      "protocol bgp transit4 { local as 64512; neighbor 192.0.2.11 as %d; ipv4 { import \
       none; export none; };"
      (if context = "internal" then 64512 else 64513)
  | other -> failwith ("Unexpected BGP context " ^ other)
;;

let check_native context forwarders clause expected =
  let config, run =
    match context with
    | "options" | "zone.primary" ->
      let header =
        if context = "options"
        then "options {\n"
        else "zone \"example.test\" {\ntype primary;\nfile \"db.example.test\";\n"
      in
      let extra = if forwarders then "forwarders {\n192.0.2.1;\n};\n" else "" in
      ( header ^ clause ^ "\n" ^ extra ^ "};\n"
      , fun path -> Probe.run "named-checkconf" [ "-p"; path ] )
    | _ ->
      ( sprintf
          "router id 192.0.2.10; protocol device links { }\n%s\n%s\n}\n"
          (bgp_header context)
          clause
      , fun path -> Probe.run "bird" [ "-p"; "-c"; path ] )
  in
  let lines text =
    String.trim text |> String.split_on_char '\n' |> List.map String.trim
  in
  match expected, Probe.with_file config run with
  | Accept, Ok text when context = "options" || context = "zone.primary" ->
    (* named-checkconf prints check-names before the zone file *)
    let normalized =
      match lines config with
      | zone :: "type primary;" :: file :: names :: rest
        when String.starts_with ~prefix:"check-names " names ->
        zone :: "type primary;" :: names :: file :: rest
      | rows -> rows
    in
    if normalized <> lines text
    then failwith (sprintf "Different normalized clauses\n%s\n%s" config text)
  | Accept, Ok _ -> ()
  | (Reject affix | Restricted affix), Error (out, err)
    when String.includes ~affix (out ^ err) -> ()
  | _, Error (out, err) ->
    failwith (sprintf "Unexpected rejection\n%s\n%s%s" config out err)
  | _, Ok _ -> failwith ("Unexpected acceptance\n" ^ config)
;;

let native_clause scope field value =
  let bgp = scope = "bgp" in
  let keyword =
    if bgp then String.split_on_char '-' field |> String.concat " " else field
  in
  let argument =
    match value with
    | `Bool true -> if bgp then "on" else "yes"
    | `Bool false -> if bgp then "off" else "no"
    | `Int n -> string_of_int n
    | `String s when List.mem field [ "interface"; "dynamic-name"; "password" ] ->
      sprintf "%S" s
    | `String s -> s
    | `Assoc [ ("keyword", `String s) ] -> s
    | `Assoc [ ("text", `String s) ] -> sprintf "%S" s
    | _ -> failwith ("Unexpected argument for " ^ field)
  in
  sprintf "%s %s;" keyword argument
;;

let check schema profile context sample =
  let open Yojson.Safe.Util in
  let scope = member "scope" sample |> to_string in
  let field = member "field" sample |> to_string in
  let value = member "value" sample in
  let extra = member "followUp" sample |> to_bool in
  let clause = native_clause scope field value in
  let expected =
    if extra
    then Accept
    else if scope = "bgp"
    then bird context clause
    else bind scope field value
  in
  let id = scope ^ "." ^ field in
  let input =
    match member "document" sample with
    | `Null ->
      let args = `Assoc [ "value", value ] in
      let item = `Assoc [ "form", `String id; "args", args ] in
      `Assoc [ "scope", `String scope; "items", `List [ item ] ]
    | document -> document
  in
  let rendered =
    Document.decode schema input |> Result.map Polyglot_native.Render.document
  in
  (* identical bytes need only one native check, restricted inputs use the fixture *)
  let text =
    match expected, member "rendered" sample, rendered with
    | Restricted _, `Null, Error _ -> clause
    | (Accept | Reject _), `String nix, Ok native when clause = nix && clause = native ->
      nix
    | _, nix, native ->
      let actual =
        match native with
        | Ok s -> s
        | Error e -> e
      in
      failwith
        (sprintf
           "Expected %s for %s\nNix %s\nOCaml %s"
           clause
           id
           (Yojson.Safe.to_string nix)
           actual)
  in
  check_native context (extra && field = "forward") text expected;
  let construction, status, reason =
    match expected with
    | Accept -> "generated", "accepted", ""
    | Reject diagnostic -> "generated", "rejected", diagnostic
    | Restricted diagnostic -> "restricted", "rejected", diagnostic
  in
  printf
    "%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n"
    profile
    (if extra then "follow-up" else "generic")
    context
    field
    text
    construction
    status
    reason;
  expected
;;

let () =
  let schema, profile, samples =
    match Sys.argv with
    | [| _; path; profile; file |] ->
      let schema =
        match Schema_json.decode (Yojson.Safe.from_file path) with
        | Ok s -> s
        | Error msg -> failwith msg
      in
      schema, profile, Yojson.Safe.Util.to_list (Yojson.Safe.from_file file)
    | _ -> failwith "usage: check_families SCHEMA PROFILE SAMPLES"
  in
  let run context scope fields total accepted extra =
    let open Yojson.Safe.Util in
    let rows = List.filter (fun row -> member "scope" row = `String scope) samples in
    let follow, generic =
      List.partition (fun row -> member "followUp" row |> to_bool) rows
    in
    let names = List.map (member "field") generic |> List.sort_uniq compare in
    if
      List.length names <> fields
      || List.length generic <> total
      || List.length follow <> extra
    then failwith ("Changed sample matrix for " ^ context);
    let outcomes = List.map (check schema profile context) generic in
    let count f = List.length (List.filter f outcomes) in
    let restricted =
      count (function
        | Restricted _ -> true
        | _ -> false)
    in
    if count (( = ) Accept) <> accepted
    then failwith ("Changed acceptance count for " ^ context);
    List.iter (fun row -> ignore (check schema profile context row)) follow;
    eprintf
      "%s %s accepted %d/%d generic (%d unconstructible), %d follow-ups\n"
      profile
      context
      accepted
      total
      restricted
      extra
  in
  print_endline
    "profile\tseries\tcontext\tfield\tclause\tconstruction\tnative\tdiagnostic";
  match profile with
  | "bind" ->
    run "options" "options" 119 379 357 3;
    run "zone.primary" "zone.primary" 29 86 80 2
  | "bird2" | "bird3" ->
    let fields, total = if profile = "bird2" then 68, 179 else 69, 183 in
    List.iter
      (fun (context, rejected) -> run context "bgp" fields total (total - rejected) 0)
      [ "template", 4; "external", 14; "internal", 23 ]
  | _ -> failwith ("Unknown profile " ^ profile)
;;
