open Cmdliner

let optional name parser docv doc =
  Arg.(value & opt (some parser) None & info [ name ] ~docv ~doc)
;;

let required_arg name parser docv doc =
  Arg.(required & opt (some parser) None & info [ name ] ~docv ~doc)
;;

let hosts =
  Arg.enum
    Compiler.
      [ "bind", Bind; "bird", Bird None; "bird2", Bird (Some 2); "bird3", Bird (Some 3) ]
;;

let descriptors =
  optional
    "descriptors"
    Arg.file
    "FILE"
    "Read configured BIND clause descriptors. Required with a BIND source tree except \
     for partial inventory."
;;

let input =
  let host =
    optional
      "host"
      hosts
      "HOST"
      "Use $(b,bind), $(b,bird2) or $(b,bird3) with --source. $(b,bird) detects the \
       major from VERSION."
  in
  let source =
    optional
      "source"
      Arg.dir
      "DIR"
      "Path to a BIND release or prepared BIRD build with Bison XML."
  in
  let schema =
    optional
      "schema"
      Arg.file
      "FILE"
      "Read a saved schema instead of --host and --source."
  in
  Term.(const Compiler.input $ host $ source $ schema $ descriptors)
;;

let status = function
  | Ok () -> 0
  | Error message ->
    Printf.eprintf "polyglot: %s\n%!" message;
    1
;;

let command name doc term =
  let exits =
    Cmd.Exit.info 1 ~doc:"Input, schema or output error." :: Cmd.Exit.defaults
  in
  Cmd.v (Cmd.info name ~doc ~exits) Term.(const status $ term)
;;

let generate =
  let targets =
    Arg.enum Compiler.[ "schema", Schema; "nix", Nix; "nixos", Nixos; "docs", Docs ]
  in
  let scope = optional "scope" Arg.string "ID" "Use this scope as the generation root." in
  let target =
    required_arg
      "target"
      targets
      "TARGET"
      "Output $(b,schema), $(b,nix), $(b,nixos) or $(b,docs)."
  in
  let out =
    required_arg "out" Arg.string "DIR" "Write files in a new or empty directory."
  in
  command
    "generate"
    "Generate an interface from source or a saved schema."
    Term.(const Compiler.generate $ input $ scope $ target $ out)
;;

let values =
  required_arg "values" Arg.file "FILE" "JSON document with scope and ordered items."
;;

let resolve =
  command
    "resolve"
    "Show inherited BIRD peer fields and membership for an ordered document."
    Term.(const Compiler.resolve $ input $ values)
;;

let render =
  command
    "render"
    "Print a configuration fragment from ordered JSON values."
    Term.(const Compiler.render $ input $ values)
;;

let inspect =
  let values =
    optional
      "values"
      Arg.file
      "FILE"
      "Show direct program effects for these JSON values. Calls are left opaque."
  in
  command
    "inspect"
    "Report schema coverage or inspect programs in a values document. With upstream \
     input, include the individual alternatives and their projection."
    Term.(const Compiler.inspect $ input $ values)
;;

let inventory =
  let host = required_arg "host" hosts "HOST" "Use bind, bird, bird2 or bird3." in
  let source = required_arg "source" Arg.dir "DIR" "Release or configured source tree." in
  command
    "inventory"
    "List upstream evidence before applying a publishing recipe."
    Term.(const Compiler.inventory $ host $ source $ descriptors)
;;

let diff =
  let path i docv = Arg.(required & pos i (some file) None & info [] ~docv) in
  command
    "diff"
    "Compare inventories, schemas or saved inspection reports from one host."
    Term.(const Compiler.diff $ path 0 "BEFORE" $ path 1 "AFTER")
;;

let () =
  let info =
    Cmd.info
      "polyglot"
      ~version:Polyglot.Version.value
      ~doc:"Derive configuration interfaces from program descriptions."
  in
  exit
    (Cmd.eval' (Cmd.group info [ generate; inspect; render; resolve; inventory; diff ]))
;;
