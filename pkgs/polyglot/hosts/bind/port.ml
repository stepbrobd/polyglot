open Polyglot

(* include the return type and whole callers so changes to early exits
   or error propagation invalidate the range check *)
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
  fun ?(last = String.equal "}") name expected ->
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
      |> List.filter_mapi (fun i s ->
        if String.starts_with ~prefix s then Some i else None)
    in
    match starts with
    | [ i ] when i > 0 ->
      let finish = stop i in
      let body = Array.sub lines (i - 1) (finish - i + 2) |> Array.to_list in
      verify name expected body;
      Schema.origin path i ~last:(finish + 1), body
    | _ -> invalid ()
;;

let read source =
  let file path = sections path (Source.read source path) in
  let check =
    file
      "lib/isccfg/check.c"
      "f1dccd290506c5587d75fb39a8412bba0814d5b6529ad0dc8321a8951bfc8d4c"
  and parser =
    file
      "lib/isccfg/parser.c"
      "2f4a10d6f8eab5a645ba653a07938a18a3fb8b7a308b9a7c0722946023d20a42"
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
    ; fst
        (parser
           "cfg_parse_uint32"
           ~last:(fun line ->
             String.starts_with ~prefix:"&cfg_rep_uint32," (String.trim line))
           "be122510e8dcbac1b3f2857293768e5354faea7da82a781d0a30dbcfc610bbed")
    ; fst
        (parser
           "cfg_map_get"
           "383d1ea7e601dde29f6ffdfc5b6ac4ba698b4fe297d2ef447e3b2d43c7f4f39f")
    ]
  in
  names, origins
;;
