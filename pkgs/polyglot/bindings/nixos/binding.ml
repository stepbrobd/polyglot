let select schema =
  let t = Polyglot.Schema.data schema in
  match t.language, t.root with
  | "bind", "options" -> Ok [%blob "bind/binding.nix"]
  | "bird", "root" -> Ok [%blob "bird/binding.nix"]
  | language, scope ->
    Error (Printf.sprintf "no NixOS binding for %s scope %s" language scope)
;;
