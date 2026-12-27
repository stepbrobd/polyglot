open Polyglot

(* include the return type and whole callers so changes to early exits
   or error propagation invalidate the range check *)
let section path lines ?(last = String.equal "}") name =
  let prefix = name ^ "(" in
  let invalid () = Source.fail "%s: stale options.port evidence for %s" path name in
  let rec stop i =
    if i >= Array.length lines
    then invalid ()
    else if last lines.(i)
    then i
    else stop (i + 1)
  in
  let starts =
    Array.to_list lines
    |> List.filter_mapi (fun i s -> if String.starts_with ~prefix s then Some i else None)
  in
  match starts with
  | [ i ] when i > 0 ->
    let finish = stop i in
    let body = Array.sub lines (i - 1) (finish - i + 2) |> Array.to_list in
    Schema.origin path i ~last:(finish + 1), body
  | _ -> invalid ()
;;

let sections path text directives =
  let lines = String.split_on_char '\n' text in
  let verify label expected lines =
    let actual =
      lines
      |> List.map String.trim
      |> List.filter (( <> ) "")
      |> String.concat "\n"
      |> Source.digest
    in
    if actual <> expected
    then Source.fail "%s: stale options.port evidence for %s, got %s" path label actual
  in
  let rec cpp continued = function
    | [] -> []
    | line :: rest when continued || String.starts_with ~prefix:"#" (String.trim line) ->
      line :: cpp (String.ends_with ~suffix:"\\" line) rest
    | _ :: rest -> cpp false rest
  in
  verify "preprocessor directives" directives (cpp false lines);
  let lines = Array.of_list lines in
  fun name expected ->
    let origin, body = section path lines name in
    verify name expected body;
    origin, body
;;

(* the range check relies on the value surviving tokenization and conversion *)
let parser_file source path expected =
  let text = Source.read source path in
  let actual = List.assoc path (Source.files source) in
  if actual <> expected
  then Source.fail "%s: stale options.port evidence, got %s" path actual;
  let lines = String.split_on_char '\n' text |> Array.of_list in
  fun ?last name -> fst (section path lines ?last name)
;;

let read source =
  let path = "lib/isccfg/check.c" in
  let check =
    sections
      path
      (Source.read source path)
      "f1dccd290506c5587d75fb39a8412bba0814d5b6529ad0dc8321a8951bfc8d4c"
  and parser =
    parser_file
      source
      "lib/isccfg/parser.c"
      "f78d572c386beaca52675658c4cc246e5781450732ab37e8ae092b51b10ed5fd"
  and lex =
    parser_file
      source
      "lib/isc/lex.c"
      "2dd54783dabd9ae44e3ba66bb02ed69e91d9d994924f25468b477992a3fb6635"
  and parseint =
    parser_file
      source
      "lib/isc/parseint.c"
      "bb6a26b45b3bfe6a7c763dd7d570b6d7e39a9be0d2032293a0d1fbb476a88faf"
  in
  let options, body =
    check
      "check_options"
      "0137a7555733bd5be10a9a928984a0e0d7730751422baca28b5321b15a877fdd"
  in
  let call line =
    match String.split_on_char '"' (String.trim line) with
    | [ "tresult = check_port(options, logctx, "; name; _ ] -> Some name
    | _ -> None
  in
  let names = List.filter_map call body in
  if not (List.mem "port" names) then Source.fail "stale options.port guard";
  let origins =
    [ fst
        (check
           "check_port"
           "10fce19fcd3466d8cbb75a126570dc13599271423349a2b30082cea008d59e24")
    ; options
    ; fst
        (check
           "isccfg_check_namedconf"
           "866c793aff0e5f14318ca202a24715cec9a7d006b211f7343958f28479b298ea")
    ; parser "cfg_parse_uint32" ~last:(fun line ->
        String.starts_with ~prefix:"&cfg_rep_uint32," (String.trim line))
    ; parser "cfg_map_get"
    ; parser "cfg_gettoken"
    ; lex "isc_lex_gettoken"
    ; parseint "isc_parse_uint32"
    ]
  in
  names, origins
;;

(* Tuple headers use different bounds from socket addresses. Some checks
   run only when the daemon installs the list. *)
let header_limits source =
  let read path =
    let lines = String.split_on_char '\n' (Source.read source path) |> Array.of_list in
    fun key test bound ->
      let invalid () = Source.fail "%s: stale port check after %s" path key in
      let starts =
        Array.to_list lines
        |> List.filter_mapi (fun n line ->
          if String.includes ~affix:key line then Some n else None)
      in
      match starts with
      | [ first ] ->
        let rec find n pattern =
          if n >= Array.length lines || n > first + 18 || lines.(n) = "}" then invalid ();
          if String.trim lines.(n) = pattern then n else find (n + 1) pattern
        in
        let last =
          find
            (find first test)
            (if path = "lib/isccfg/check.c"
             then "result = ISC_R_RANGE;"
             else "return ISC_R_RANGE;")
        in
        bound, Schema.origin ~last:(last + 1) path (first + 1)
      | _ -> invalid ()
  in
  let check = read "lib/isccfg/check.c" in
  let remote =
    read
      "bin/named/config.c"
      {|cfg_tuple_get(list, "port")|}
      "if (val > UINT16_MAX) {"
      65535L
  in
  let forward =
    read
      "bin/named/server.c"
      {|cfg_tuple_get(forwarders, "port")|}
      "if (val > UINT16_MAX) {"
      65535L
  in
  let alternate =
    check {|cfg_tuple_get(alternates, "port")|} "if (val > UINT16_MAX) {" 65535L
  in
  let listen =
    check
      {|cfg_tuple_get(ltup, "port")|}
      "cfg_obj_asuint32(portobj) >= UINT16_MAX)"
      65534L
  in
  let transfer =
    check
      {|cfg_tuple_get(aclobj, "port-transport"), "port")|}
      "cfg_obj_asuint32(obj_port) >= UINT16_MAX)"
      65534L
  in
  let select scope = function
    | "remote-servers" | "primaries" | "parental-agents" | "also-notify" -> Some remote
    | "forwarders" -> Some forward
    | "dual-stack-servers" -> Some alternate
    | "listen-on" | "listen-on-v6" -> Some listen
    | "allow-transfer" when String.starts_with ~prefix:"zone." scope -> Some transfer
    | _ -> None
  in
  let refine scope (f : Schema.form) =
    match select scope f.name with
    | None -> f
    | Some (bound, source) ->
      let arg = function
        | ( "port"
          , Schema.Optional_arg
              { prefix = " port "; item = Integer [ (0L, 4294967295L) ] } ) ->
          "port", Schema.Optional_arg { prefix = " port "; item = Integer [ 0L, bound ] }
        | "port", _ -> Source.fail "unexpected port in %s.%s" scope f.name
        | arg -> arg
      in
      if not (List.mem_assoc "port" f.args)
      then Source.fail "missing port in %s.%s" scope f.name;
      { f with args = List.map arg f.args; origins = f.origins @ [ source ] }
  in
  fun (s : Schema.scope) -> { s with forms = List.map (refine s.id) s.forms }
;;
