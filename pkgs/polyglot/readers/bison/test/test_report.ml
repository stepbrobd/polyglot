open Polyglot_bison.Report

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
  let command = rule "command" [ {|"show  & <time>"|} ] in
  assert (List.mem command (reachable report));
  let keep p = not (List.mem "CLI" p.rhs) in
  let config = reachable ~keep report in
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
  reject {|percent_prec="NEG"|} {|percent_prec="sum"|};
  reject {|name="CLI"|} {|name="&quot;show &amp; &lt;time&gt;&quot;"|};
  reject "<empty/>" "<empty/><symbol>NUM</symbol>";
  reject "<empty/>" "<symbol>NUM</symbol>";
  reject "</automaton>" ""
;;
