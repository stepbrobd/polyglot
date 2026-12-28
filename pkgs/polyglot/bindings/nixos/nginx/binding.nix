{ runtime, schema }:
let path = "services/web-servers/nginx/default.nix"; in
{ config, lib, options, modulesPath, pkgs, ... }:
let
  cfg = config.services.nginx;
  input = cfg.settings;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "main";
  # the stock module opens these blocks itself
  blocks = [ "events" "http" "stream" ];
  outer = if input == null then null else input // lib.genAttrs blocks (_: null);
  body = scope: ((api scope).fromMerged (input.${scope} or null)).text;

  # the directives of a scope that the settings define and nginx accepts once
  once = scope: values: map (form: form.name) (builtins.filter
    (form: form.cardinality == "optional" && values.${form.name} or null != null)
    schema.scopes.${scope});
  replaced = {
    "" = once "main" outer;
    http = once "http" (if input.http == null then { } else input.http);
  };
  mark = "# services.nginx.settings.http";
  # Leave out what the stock module writes for these directives, and put the settings in its
  # http block. The words of nginx can contain semicolons and braces
  merge = text:
    let
      inherit (schema.grammar.text) string comment word;
      parts = builtins.split "(${string}|${comment}|${word}|[;{}])" text;
      step = { index, place, name, start, dropped, found }@state: part:
        let
          token = builtins.head part;
          next = state // { index = index + 1; };
          key = lib.concatStringsSep "." place;
        in
        if found || builtins.isString part then next
        else if token == mark then next // { found = place == [ "http" ]; }
        else if builtins.match comment token != null then next
        else if token == "{" then next // { place = place ++ [ name ]; name = null; }
        else if token == "}" then next // { place = lib.init place; }
        else if token == ";" then next // {
          name = null;
          dropped = dropped ++ lib.optional (builtins.elem name (replaced.${key} or [ ])) { first = start; last = index; };
        }
        else if name == null then next // { name = token; start = index; }
        else next;
      result = builtins.foldl' step
        { index = 0; place = [ ]; name = null; start = 0; dropped = [ ]; found = false; }
        parts;
      keep = index: part:
        if lib.any (span: span.first <= index && index <= span.last) result.dropped then ""
        else if builtins.isString part then part
        else if builtins.head part == mark then body "http"
        else builtins.head part;
    in
    assert result.found || throw "services.nginx.settings cannot find the http block of the stock file";
    (root.fromMerged outer).text + "\n" + lib.concatStrings (lib.imap0 keep parts);

  # The formatter of the stock module can change words with quotes or braces. nginx itself
  # stops at the first problem, often a certificate, name or path that only the target has,
  # so the build counts errors in the text alone
  check = flags: name: text:
    pkgs.runCommandLocal name
      {
        inherit text;
        __structuredAttrs = true;
        nativeBuildInputs = [ pkgs.buildPackages.gixy ];
      } ''
      printf '%s\n' "$text" > "$out"
      if ! gixy ${lib.cli.toCommandLineShellGNU { } flags} "$out"; then
        echo "Add the name of a check to services.nginx.checkConfig.skips to accept what it reports" >&2
        exit 1
      fi
      ${lib.optionalString (pkgs.stdenv.buildPlatform.canExecute pkgs.stdenv.hostPlatform) ''
        ${cfg.package}/bin/nginx -t -e stderr -p "$TMPDIR" -c "$out" 2> "$TMPDIR/log" || true
        if grep -E 'unknown directive|directive is (duplicate|not allowed here)|invalid number of arguments|is not terminated by|has no opening|unexpected ("|end of file)' "$TMPDIR/log" >&2; then
          exit 1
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
      nginx = stock // lib.optionalAttrs set {
        eventsConfig = stock.eventsConfig + "\n" + body "events";
        commonHttpConfig = mark + "\n" + stock.commonHttpConfig;
        streamConfig = stock.streamConfig + "\n" + body "stream";
      };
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
      These settings go into the nginx.conf of the stock module, which keeps its MIME types, its defaults and the `virtualHosts` that other modules declare. A directive in `settings` or `settings.http` replaces the line that the stock module writes for it, including those of the `recommended` options. `config` and `httpConfig` cannot be set as well. The service needs its own `daemon` and `pid`.

      The servers in `settings.http` come before the virtual hosts, and nginx uses the first server of an address by default. Add `default_server` to a `listen` directive to choose another one.

      Values are plain text, which Polyglot quotes where nginx needs it. nginx still replaces variables such as `$host` in them. `rewrites` and `access` keep the order of directives that nginx runs or tests one after the other.

      The settings do not pass through the formatter of the stock module. With `checkConfig.enable`, the build runs `gixy`, and `nginx -t` for unknown, repeated or misplaced directives. It cannot check certificates, host names or paths, which only exist on the target.

      Open the ports in the firewall yourself, and keep secrets out of the Nix store.
    '';
  };
}
