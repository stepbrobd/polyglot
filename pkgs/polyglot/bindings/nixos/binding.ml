type t =
  { path : string list
  ; source : string
  }

let select schema =
  let t = Polyglot.Schema.data schema in
  let at name source = Ok { path = [ "services"; t.language; name ]; source } in
  match t.language, t.root with
  | "caddy", "root" -> at "caddyfile" [%blob "caddy/binding.nix"]
  | "bind", "named" -> at "settings" [%blob "bind/binding.nix"]
  | "openntpd", "root" -> at "settings" [%blob "openntpd/binding.nix"]
  | "bird", "root"
    when List.exists (fun prefix -> String.starts_with ~prefix t.version) [ "2."; "3." ]
    -> at "settings" [%blob "bird/binding.nix"]
  | language, scope ->
    Error (Printf.sprintf "no NixOS binding for %s scope %s" language scope)
;;
