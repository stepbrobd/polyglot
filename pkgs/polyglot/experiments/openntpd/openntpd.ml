open Polyglot
open Polyglot_bison

let ok = function
  | Ok x -> x
  | Error e -> Source.fail "%s" e
;;

let spell (report : Report.t) epilogue =
  let spacing = Re.Perl.compile_pat {|[ \t]+|} in
  let lines =
    Polyglot_c.active ~keep_literals:true epilogue
    |> String.split_on_char '\n'
    |> List.map (fun line -> Re.replace_string spacing ~by:" " (String.trim line))
    |> List.filter (( <> ) "")
  in
  let count s = List.length (List.filter (String.equal s) lines) in
  let scanner =
    [ {|case '"':|}
    ; "if (c == '-' || isdigit(c)) {"
    ; "} while ((c = lgetc(0)) != EOF && isdigit(c));"
    ]
  in
  let size = Re.Perl.compile_pat {|^(?:u_)?char buf\[([1-9][0-9]*)\];$|} in
  (match List.filter_map (Re.exec_opt size) lines with
   | [ m ]
     when Option.value ~default:0 (int_of_string_opt (Re.Group.get m 1)) >= 257
          && List.for_all (fun line -> count line = 1) scanner -> ()
   | _ -> Source.fail "unexpected OpenNTPD scanner");
  let lookup =
    "p = bsearch(s, keywords, sizeof(keywords)/sizeof(keywords[0]), sizeof(keywords[0]), \
     kw_cmp); if (p) return (p->k_val); else return (STRING); }"
  in
  if
    count "return (strcmp(k, ((const struct keywords *)e)->k_name));" <> 1
    || (not (String.includes ~affix:lookup (String.concat " " lines)))
    || count "if ((token = lookup(buf)) == STRING)" <> 1
    || count "return (token);" <> 1
  then Source.fail "unexpected OpenNTPD keyword lookup";
  let marker = "static const struct keywords keywords[] = {" in
  let row =
    Re.Perl.compile_pat {|^\{\s*"([a-z][a-z0-9_-]*)",\s*([A-Z][A-Z_0-9]*)\s*\},?$|}
  in
  let rec table words = function
    | [] -> Source.fail "incomplete OpenNTPD keyword table"
    | "};" :: _ -> words
    | line :: rest ->
      let m =
        match Re.exec_opt row line with
        | None -> Source.fail "unrecognized OpenNTPD keyword row %S" line
        | Some m -> m
      in
      let text = Re.Group.get m 1
      and name = Re.Group.get m 2 in
      if List.exists (fun (t, word) -> t = name || word >= text) words
      then Source.fail "duplicate token or unordered keyword %s" text;
      table ((name, text) :: words) rest
  in
  let words =
    match List.drop_while (( <> ) marker) lines with
    | _ :: body when count marker = 1 -> table [] body
    | _ -> Source.fail "expected one OpenNTPD keyword table"
  in
  let check (s : Report.symbol) =
    match s.name, s.tag with
    | ("$end" | "error" | "'\\n'"), None -> None
    | "ERROR", None | "NUMBER", Some "v.number" | "STRING", Some "v.string" ->
      (* both lookup and the quoted string scanner return STRING *)
      let expected = if s.name = "STRING" then 2 else 1 in
      if count ("return (" ^ s.name ^ ");") <> expected
      then Source.fail "unexpected lexer returns for %s" s.name;
      None
    | name, None when List.mem_assoc name words -> Some name
    | _ -> Source.fail "unrecognized OpenNTPD terminal %s" s.name
  in
  if List.length (List.filter_map check report.terminals) <> List.length words
  then Source.fail "unexpected OpenNTPD keyword";
  function
  | "$@" -> Schema.Fixed ""
  | "'\\n'" -> Fixed "\n"
  (* quoted words cannot be reclassified as keywords or numbers *)
  | "STRING" -> Pattern {|"[a-zA-Z0-9.:/_#%* -]{1,255}"|}
  | "NUMBER" -> Pattern "-?[0-9]{1,18}"
  | name ->
    (match List.assoc_opt name words with
     | Some word -> Fixed word
     | None -> Source.fail "missing OpenNTPD spelling for %s" name)
;;

let outside (a : Grammar.alternative) =
  if not a.active
  then Some "outside the configuration entry point"
  else if List.exists (fun k -> k = "error" || k = "ERROR") a.rule.rhs
  then Some "parser or lexer error recovery"
  else None
;;

let read dir =
  let source = Source.create dir in
  let report = Report.read (Filename.concat dir "src/parse.xml") |> ok in
  let filename = "src/parse.y" in
  if report.filename <> filename || report.start <> "grammar"
  then Source.fail "unexpected OpenNTPD report";
  let g = Source.read source filename |> Grammar.read ~require_epilogue:true ~filename in
  let joined = Grammar.join report g.rules in
  let grammar, excluded =
    Projection.make
      ~scope:"root"
      ~origin:(fun r -> r.physical)
      ~outside
      joined
      (spell report g.epilogue)
  in
  let origins =
    List.map
      (fun (p : Schema.production) -> p.origin)
      (List.assoc report.start grammar.rules)
  in
  let file =
    Schema.form ~origins "file" [ "value", Syntax report.start ] [ Argument "value" ]
  in
  let version = Source.read source "VERSION" |> String.trim in
  Schema.check
    { language = "openntpd"
    ; version
    ; compiler = Version.value
    ; url = None
    ; files = Source.files source
    ; root = "root"
    ; identifier = None
    ; grammar = Some grammar
    ; program = None
    ; scopes = [ { id = "root"; forms = [ file ] } ]
    ; excluded
    }
  |> ok
;;
