type t =
  { path : string list
  ; source : string
  }

let select schema =
  let t = Polyglot.Schema.data schema in
  let at source = Ok { path = [ "services"; t.language; "settings" ]; source } in
  match t.language, t.root with
  | "caddy", "root" -> at [%blob "caddy/binding.nix"]
  | "bind", "named" -> at [%blob "bind/binding.nix"]
  | "nginx", "main" -> at [%blob "nginx/binding.nix"]
  | "openntpd", "root" -> at [%blob "openntpd/binding.nix"]
  | "bird", "root"
    when List.exists (fun prefix -> String.starts_with ~prefix t.version) [ "2."; "3." ]
    -> at [%blob "bird/binding.nix"]
  | language, scope ->
    Error (Printf.sprintf "no NixOS binding for %s scope %s" language scope)
;;
