{ runtime, schema }:
let path = "services/web-servers/nginx/default.nix"; in
{ config, lib, options, modulesPath, pkgs, ... }:
let
  cfg = config.services.nginx;
  input = cfg.settings;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "main";
  # The stock module opens these blocks itself. It loads the modules of the package before
  # any block, so other blocks and native text follow its file
  blocks = [ "events" "http" "stream" ];
  late = [ "mail" "statements" ];
  outer = input // lib.genAttrs (blocks ++ late) (_: null);
  rest = lib.mapAttrs (name: value: if builtins.elem name (late ++ [ "_replaced" ]) then value else null) input;
  # its first map already fixes these sizes
  sizes = { map_hash_bucket_size = "mapHashBucketSize"; map_hash_max_size = "mapHashMaxSize"; };
  http = if input.http == null then null else input.http // lib.mapAttrs (_: _: null) sizes;
  body = scope: values: "\n" + ((api scope).fromMerged values).text + "\n";

  # the directives of a scope that the settings define and nginx accepts once
  once = scope: values: map (form: form.name) (builtins.filter
    (form: form.cardinality == "optional" && values.${form.name} or null != null)
    schema.scopes.${scope});
  replaced = {
    "" = once "main" outer;
    http = lib.optionals (http != null) (once "http" http);
  };
  # Between two marks is what the stock module writes itself. Leave out its lines for these
  # directives. The words of nginx can contain semicolons and braces
  mark = "# services.nginx.settings\n";
  strip = text:
    let
      inherit (schema.grammar.text) string comment word;
      parts = builtins.split "(${string}|${comment}|${word}|[;{}])" text;
      step = { index, place, name, start, dropped }@state: part:
        let
          token = builtins.head part;
          next = state // { index = index + 1; };
        in
        if builtins.isString part || builtins.match comment token != null then next
        else if token == "{" then next // { place = place ++ [ name ]; name = null; }
        else if token == "}" then next // { place = lib.init place; }
        else if token == ";" then next // {
          name = null;
          dropped = dropped
            ++ lib.optional (builtins.elem name (replaced.${lib.concatStringsSep "." place} or [ ])) { first = start; last = index; };
        }
        else if name == null then next // { name = token; start = index; }
        else next;
      inherit (builtins.foldl' step { index = 0; place = [ ]; name = null; start = 0; dropped = [ ]; } parts) dropped;
      keep = index: part:
        if lib.any (span: span.first <= index && index <= span.last) dropped then ""
        else if builtins.isString part then part
        else builtins.head part;
    in
    lib.concatStrings (lib.imap0 keep parts);
  merge = text:
    let parts = lib.splitString mark text; in
    assert builtins.length parts == 3 || throw "services.nginx.settings cannot find its place in the stock file";
    (root.fromMerged outer).text + "\n" + builtins.head parts + strip (builtins.elemAt parts 1) + lib.last parts
    + (root.fromMerged rest).text + "\n";

  # The formatter of the stock module can change words with quotes or braces. nginx stops at
  # the first problem. The build accepts one that comes from a file, user or name of the target
  check = flags: name: text:
    pkgs.runCommandLocal name
      {
        inherit text;
        __structuredAttrs = true;
        nativeBuildInputs = [ pkgs.buildPackages.gixy ];
      } ''
      printf '%s\n' "$text" > "$out"
      if ! gixy ${lib.cli.toCommandLineShellGNU { } flags} "$out"; then
        echo "Add the name of a reported check to services.nginx.checkConfig.skips to accept it. If gixy cannot read the file, turn off services.nginx.checkConfig.enable" >&2
        exit 1
      fi
      ${lib.optionalString (pkgs.stdenv.buildPlatform.canExecute pkgs.stdenv.hostPlatform) ''
        log=$TMPDIR/log
        if ! ${cfg.package}/bin/nginx -t -e stderr -p "$TMPDIR" -c "$out" 2> "$log" && ! grep -qF 'syntax is ok' "$log"; then
          cat "$log" >&2
          if ! grep -vF '[warn]' "$log" | grep -qE '\([0-9]+: |No such file|cannot open shared object|host not found|(getpwnam|getgrnam|GeoIP_open|(xslt|xml)Parse[A-Za-z]*)\('; then
            exit 1
          fi
          echo "nginx needs something that only the target has and did not check the rest of the file" >&2
        fi
      ''}
    '';
  owned = lib.findFirst (name: input.${name} != null) null [ "daemon" "pid" ];
  write = writer: name: text:
    assert owned == null || throw "services.nginx.settings.${owned} belongs to the systemd service";
    root.owns options.services.nginx [ "config" "httpConfig" ] (writer name (merge text));

  # the stock module with the blocks of the settings and a writer that keeps their words
  module = { config, pkgs, ... }@args:
    let
      _file = "${modulesPath}/${path}";
      stock = config.services.nginx;
      set = stock.settings != null;
      nginx = stock // lib.optionalAttrs set ({
        prependConfig = stock.prependConfig + "\n" + mark;
        eventsConfig = stock.eventsConfig + body "events" input.events;
        commonHttpConfig = mark + stock.commonHttpConfig + body "http" http;
        streamConfig = stock.streamConfig + lib.optionalString (input.stream != null) (body "stream" input.stream);
      } // lib.optionalAttrs (input.http != null) (lib.concatMapAttrs
        (name: option: lib.optionalAttrs (input.http.${name} != null) { ${option} = input.http.${name}; })
        sizes));
      writers = pkgs.writers // {
        writeNginxConfig = flags: if set then write (check flags) else pkgs.writers.writeNginxConfig flags;
      };
      writeText = name: if set && name == "nginx.conf" then write pkgs.writeText name else pkgs.writeText name;
    in
    import _file
      (args // {
        config = config // { services = config.services // { inherit nginx; }; };
        pkgs = pkgs // { inherit writers writeText; };
      }) // { inherit _file; };
in
assert schema.host.name == "nginx" && schema.root == "main";
{
  disabledModules = [ path ];
  imports = [ module ];
  options.services.nginx.settings = root.settings // {
    description = root.settings.description + "\n\n" + ''
      These settings go into the nginx.conf of the stock module, which keeps its MIME types, its defaults and the `virtualHosts` that other modules declare. A directive in `settings` or `settings.http` replaces the line that the stock module writes for it, including those of the `recommended` options. One that can be repeated, such as `proxy_set_header` or `error_log`, is added to them. `config` and `httpConfig` cannot be set as well. The service needs its own `daemon` and `pid`.

      The servers in `settings.http` come before the virtual hosts, and named servers and locations are sorted by their names. nginx uses the first server of an address by default. Add `default_server` to a `listen` directive to choose another one.

      Values are plain text, which Polyglot quotes where nginx needs it. nginx still replaces variables such as `$host` in them. `rewrites` and `access` keep the order of directives that nginx runs or tests one after the other.

      The settings do not pass through the formatter of the stock module. With `checkConfig.enable`, the build runs `gixy` and `nginx -t`. nginx stops at the first certificate, host name or file that only the target has, and the rest is then unchecked.

      Only `virtualHosts` connect nginx to `security.acme`. For a certificate that the settings use, set its `group` and `reloadServices` and let `nginx.service` start after it. Open the ports in the firewall yourself, and keep secrets out of the Nix store.
    '';
  };
}
