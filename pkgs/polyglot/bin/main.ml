let () =
  let usage = "Usage: polyglot [--version]" in
  let version () = print_endline Polyglot.Version.value in
  let options = [ "--version", Arg.Unit version, "Print the version" ] in
  let unexpected arg = raise (Arg.Bad ("Unknown argument " ^ arg)) in
  Arg.parse options unexpected usage;
  if Array.length Sys.argv = 1 then Arg.usage options usage
;;
