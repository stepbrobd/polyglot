open Polyglot_bison.Report
module Grammar = Polyglot_bison.Grammar

let get = function
  | Ok x -> x
  | Error message -> failwith message
;;

let read_xml xml =
  let path = Filename.temp_file "report" ".xml" in
  Fun.protect
    ~finally:(fun () -> Sys.remove path)
    (fun () ->
       Out_channel.with_open_bin path (fun channel -> output_string channel xml);
       read path)
;;

let renumber xml =
  let pattern = Re.Perl.compile_pat {|<nonterminal symbol-number="(\d+)"|} in
  let number matched = Re.Group.get matched 1 in
  let numbers = Re.all pattern xml |> List.map number in
  let reversed = List.combine numbers (List.rev numbers) in
  Re.replace pattern xml ~f:(fun matched ->
    Printf.sprintf
      {|<nonterminal symbol-number="%s"|}
      (List.assoc (number matched) reversed))
;;

let rejects f = assert (Result.is_error (Polyglot.Source.protect f))

let check_source filename text =
  let read_source = Grammar.read ~filename in
  List.iter
    (fun n ->
       let comment = "// ignored " ^ String.make n '\\' ^ "\n%%\n" in
       let source = read_source (comment ^ "%%\ncommand: SHOW;\n") in
       assert ((List.hd source.rules).origin.line = 4))
    [ 1; 2; 3 ];
  let mapped = read_source ("#line 81 \"grammar.y\"\n" ^ text) in
  let physical = (List.hd mapped.rules).physical in
  assert (physical.path = filename && physical.line = 10);
  let mapped = (List.hd mapped.rules).origin in
  assert (mapped.path = "grammar.y" && mapped.line = 89);
  let check_region (opening, closing) =
    let prelude = [ opening; "#line 200 \"not.y\""; closing; "%%"; "command: SHOW;" ] in
    let source = read_source (String.concat "\n" prelude) in
    let origin = (List.hd source.rules).origin in
    assert (origin.path = filename && origin.line = 5)
  in
  List.iter
    check_region
    [ "/*", "%% */"; "%{", "const char *s = \"%%\"; %}"; "%initial-action {", "}" ];
  let continued =
    {|command: SHOW { trace("first\
second"); };|}
  in
  let source = read_source ("%%\n\n" ^ continued ^ "\nnext: command;\n") in
  let command_rule = List.hd source.rules in
  assert (command_rule.origin.line = 3 && command_rule.origin.last = 4);
  assert (command_rule.lines = continued && (List.nth source.rules 1).origin.line = 5);
  let empty = read_source "%%\ncommand: { emit(); } %empty; ;" in
  assert (
    match empty.rules with
    | [ { action = Some "emit();"; rhs = []; _ } ] -> true
    | _ -> false);
  rejects (fun () -> read_source ~require_epilogue:true text);
  rejects (fun () -> read_source "%%\ncommand: 'x'; NO_SUCH_TOKEN { bogus(); }\n");
  assert (
    Polyglot.Source.protect (fun () -> read_source "%%\ninput: %empty NUM;\nnext: NUM;\n")
    |> Result.map ignore
    = Error (filename ^ ":2: unexpected %empty in a nonempty rule"))
;;

let () =
  let report = get (read "example.xml") in
  let symbol name = List.find (fun s -> s.name = name) in
  let rule lhs rhs = List.find (fun p -> p.lhs = lhs && p.rhs = rhs) report.productions in
  assert (report.start = "config");
  assert (report.filename = "example.y");
  assert ((symbol "NUM" report.terminals).tag = Some "n");
  assert ((symbol "sum" report.nonterminals).tag = Some "n");
  assert ((symbol "'+'" report.terminals).fixity = Some (1, Left));
  assert ((symbol "NEG" report.terminals).fixity = Some (2, Precedence));
  assert ((rule "sum" [ "'-'"; "sum" ]).precedence = Some "NEG");
  let empty = rule "entries" [] in
  let entries = rule "entries" [ "entries"; "';'"; "$@1"; "NUM"; "@2"; "sum" ] in
  assert (syntax empty = []);
  assert (syntax entries = [ 1, "entries"; 2, "';'"; 4, "NUM"; 6, "sum" ]);
  let partial =
    { report with productions = List.filter (fun p -> p.lhs <> "sum") report.productions }
  in
  assert (not (List.mem entries (reachable partial)));
  let command = rule "command" [ {|"show  & <time>"|} ] in
  assert (List.mem command (reachable report));
  let keep p = not (List.mem "CLI" p.rhs) in
  let config = reachable ~keep report in
  let text = In_channel.with_open_bin report.filename In_channel.input_all in
  check_source report.filename text;
  let source = Grammar.read ~filename:report.filename text in
  let declarations = Grammar.declarations source.prelude in
  assert (declarations "%token" = [ "CLI", None; "SHOW", None; "NUM", Some "n" ]);
  assert (declarations "%type" = [ "sum", Some "n" ]);
  assert (declarations "%start" = [ "config", None ]);
  let joined = Grammar.join ~keep report source.rules in
  assert (List.map snd joined = [ true; false; false; true; true; true; true; true ]);
  let first = List.hd source.rules in
  assert (first.origin.path = report.filename && first.origin.line = 9);
  assert ((List.nth source.rules 2).rhs = command.rhs);
  let empty = List.nth source.rules 3 in
  assert (empty.origin.line = 12 && empty.rhs = []);
  let actions = List.nth source.rules 4 in
  assert (actions.rhs = [ "entries"; "';'"; "$@"; "NUM"; "$@"; "sum" ]);
  assert (actions.midrules = [ "trace();"; "$<n>$ = $4;" ]);
  let duplicate_first = List.mapi (fun i r -> if i = 1 then first else r) source.rules in
  rejects (fun () -> Grammar.join report duplicate_first);
  let duplicate = { command with number = List.length report.productions } in
  let tagged =
    Grammar.report_tags
      { report with productions = [ entries; entries; command; duplicate ] }
  in
  assert (
    List.map snd tagged
    = [ "entries ';' $@ NUM $@ sum"
      ; "entries ';' $@ NUM $@ sum #2"
      ; {|"show  & <time>"|}
      ; {|"show  & <time>" #2|}
      ]);
  rejects (fun () ->
    Grammar.join
      ~keep:(fun p -> p.number <> duplicate.number)
      { report with productions = report.productions @ [ duplicate ] }
      (List.nth source.rules 2 :: source.rules));
  assert (
    config
    = List.filter
        (fun p -> p.lhs <> "$accept" && p <> command && keep p)
        report.productions);
  let xml = In_channel.with_open_bin "example.xml" In_channel.input_all in
  let permuted = renumber xml in
  assert (permuted <> xml);
  assert (get (read_xml permuted) = report);
  let reject old replacement =
    let changed = Re.replace_string (Re.compile (Re.str old)) ~by:replacement xml in
    assert (Result.is_error (read_xml changed))
  in
  reject "<symbol>NUM</symbol>" "<symbol>MISSING</symbol>";
  reject "<symbol>$end</symbol>" "<symbol>NUM</symbol>";
  reject {|token-number="0"|} {|token-number="111"|};
  reject "<lhs>@2</lhs>" "<lhs>$@1</lhs>";
  reject "<symbol>$@1</symbol>" "<symbol>@2</symbol>";
  reject {|percent_prec="NEG"|} {|percent_prec="sum"|};
  reject {|name="CLI"|} {|name="&quot;show &amp; &lt;time&gt;&quot;"|};
  reject "<empty/>" "<empty/><symbol>NUM</symbol>";
  reject "<empty/>" "<symbol>NUM</symbol>";
  reject "</automaton>" ""
;;
