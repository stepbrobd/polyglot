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

let delegated language id =
  let bind name = Some [ "services"; "bind"; name ] in
  match language, id with
  | "bind", "options.listen-on" -> bind "listenOn"
  | "bind", "options.listen-on-v6" -> bind "listenOnIpv6"
  | "bind", "options.allow-query-cache" -> bind "cacheNetworks"
  | "bind", "options.blackhole" -> bind "blockedNetworks"
  | "bind", "options.forward" -> bind "forward"
  | "bind", "options.forwarders" -> bind "forwarders"
  | "bind", "options.directory" -> bind "directory"
  | "bind", ("options.pid-file" | "named.controls") -> bind "configFile"
  | _ -> None
;;
