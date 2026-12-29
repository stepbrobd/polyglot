{ runtime, schema }:
let path = "services/web-servers/nginx/default.nix"; in
{ config, lib, options, modulesPath, pkgs, ... }:
let
  cfg = config.services.nginx;
  stock = options.services.nginx;
  input = cfg.settings;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "main";
  http = (api "http").fromMerged input.http;

  # What these options write has its place in the settings
  replaced = [
    "appendConfig"
    "appendHttpConfig"
    "clientMaxBodySize"
    "commonHttpConfig"
    "config"
    "defaultMimeTypes"
    "eventsConfig"
    "experimentalZstdSettings"
    "httpConfig"
    "logError"
    "lua.enable"
    "mapHashBucketSize"
    "mapHashMaxSize"
    "prependConfig"
    "proxyCachePath"
    "proxyTimeout"
    "recommendedBrotliSettings"
    "recommendedGzipSettings"
    "recommendedOptimisation"
    "recommendedTlsSettings"
    "recommendedUwsgiSettings"
    "resolver"
    "serverNamesHashBucketSize"
    "serverNamesHashMaxSize"
    "serverTokens"
    "sslCiphers"
    "sslProtocols"
    "streamConfig"
    "typesHashMaxSize"
    "uwsgiTimeout"
    "workerProcesses"
  ];
  shaping = stock // { "lua.enable" = stock.lua.enable; };
  # some defaults are not empty, and a module that forces one only drops what others define
  forced = option: option.highestPrio < lib.modules.defaultOverridePriority
    && lib.all (value: value == option.default) option.definitions;
  owned = lib.findFirst (name: input.${name} != null) null [ "daemon" "pid" "quic_bpf" "user" ];
  # nginx can stop at a certificate of the target before it sees the second one
  twice = builtins.filter (name: input.http.upstream.${name} or null != null) (builtins.attrNames cfg.upstreams);

  # The stock module writes its virtual hosts between two marks. The rest of its file is not used
  mark = "# services.nginx.virtualHosts\n";
  merge = file:
    let
      parts = lib.splitString mark file;
      # a trimmed text would lose its references to the store
      hosts = let text = builtins.elemAt parts 1; in lib.optionalString (lib.trim text != "") text;
      lines = texts: lib.concatMapStrings (text: text + "\n") (builtins.filter (text: text != "") texts);
      # virtual hosts of other modules refer to these, so the text is the one of the stock module
      parameter = key: value: if builtins.isBool value then lib.optionalString value " ${key}" else " ${key}=${toString value}";
      upstream = name: { servers, extraConfig, ... }: "upstream ${name} {\n"
        + lines (lib.mapAttrsToList (address: parameters: "server ${address}${lib.concatStrings (lib.mapAttrsToList parameter parameters)};") servers ++ [ extraConfig ])
        + "}";
      connection = "$connection_upgrade";
      declared = lib.hasInfix "${connection}{" (lib.replaceStrings [ " " "\t" "\n" ] [ "" "" "" ] http.text);
      # virtual hosts expect the parameters and the variable for `proxyWebsockets`. The map comes
      # after the settings, which can only change the size of its tables before the first one
      body = [
        (lib.optionalString (hosts != "") "include ${cfg.package}/conf/fastcgi.conf;\ninclude ${cfg.package}/conf/uwsgi_params;")
        http.text
      ] ++ map (ech: "ssl_ech_file ${ech.configFile};") cfg.echConfigurations ++ lib.mapAttrsToList upstream cfg.upstreams ++ [
        (lib.optionalString (hosts != "" && !declared) "map $http_upgrade ${connection} { default upgrade; '' close; }")
        hosts
      ];
    in
    assert builtins.length parts == 3 || throw "services.nginx.settings cannot find the virtual hosts of the stock file";
    # The service needs some of these, and gixy refuses a file without the number of workers or
    # with the version in its answers. Modules load before any block
    lines [
      "daemon off;"
      "pid /run/nginx/nginx.pid;"
      (lib.optionalString ((cfg.package.dynamicModules or [ ]) != [ ]) "include ${cfg.package}/etc/nginx/dynamic-modules.conf;")
      (lib.optionalString cfg.enableQuicBPF "quic_bpf on;")
      (lib.optionalString (input.error_log == null) "error_log stderr;")
      (lib.optionalString (input.worker_processes == null) "worker_processes auto;")
      (root.fromMerged (input // { http = null; })).text
      (lib.optionalString (input.events == null) "events { }")
      (lib.optionalString (input.http != null || lines body != "") (
        "http {\n" + lines ([ (lib.optionalString (input.http.server_tokens or null == null) "server_tokens off;") ] ++ body) + "}"
      ))
    ];

  # The formatter of the stock module can change words with quotes or braces. nginx stops at
  # the first problem. The build accepts one that comes from a file, user or name of the target.
  # The store is the same there, so a file that it lacks is an error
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
          if ! grep -vE '\[warn\]|"${builtins.storeDir}/.*No such file' "$log" | grep -qE '\([0-9]+: |No such file|cannot open shared object|host not found|(getpwnam|getgrnam|GeoIP_open|(xslt|xml)Parse[A-Za-z]*)\('; then
            exit 1
          fi
          echo "nginx needs something that only the target has and did not check the rest of the file" >&2
        fi
      ''}
    '';
  write = writer: name: file:
    assert owned == null || throw "services.nginx.settings.${owned} belongs to the systemd service";
    assert twice == [ ] || throw "services.nginx.settings.http.upstream and services.nginx.upstreams both define ${lib.concatStringsSep ", " twice}";
    root.owns shaping (builtins.filter (name: !forced shaping.${name}) replaced) (writer name (merge file));

  # the stock module with a file that only serves for its virtual hosts
  module = { config, pkgs, ... }@args:
    let
      _file = "${modulesPath}/${path}";
      service = config.services.nginx;
      set = service.settings != null;
      nginx = service // lib.optionalAttrs set {
        commonHttpConfig = mark;
        appendHttpConfig = mark;
        # either text would replace the virtual hosts, even a blank one
        config = "";
        httpConfig = "";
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
      These settings are the complete nginx.conf, apart from the `virtualHosts` and `upstreams` of the service, which follow them because other modules declare their sites there. The other options that write to the file cannot be set as well, including `recommendedTlsSettings`, `clientMaxBodySize` and the extra text. If another module defines one, reset the whole option with `lib.mkForce` and write what it needs here. nginx then uses its own defaults, such as its own TLS ciphers, bodies of at most 1 MB and no MIME types. For MIME types, include a file such as `''${pkgs.mailcap}/etc/nginx/mime.types`.

      `recommendedProxySettings` only adds its headers to the locations of `virtualHosts` that have a `proxyPass`. It changes neither the servers of these settings nor a `proxy_pass` in extra text. Those locations then ignore a `proxy_set_header` of these settings, since nginx inherits headers only into a location without its own.

      Unless the settings provide them, the file contains `worker_processes auto`, `server_tokens off`, an `events` block and an `error_log` to the journal. It also contains what the service needs: the PID path, the dynamic modules of the package, the files of `echConfigurations` and `quic_bpf` with `enableQuicBPF`. With virtual hosts, it contains the FastCGI and uWSGI parameters of the package and the variable for `proxyWebsockets`.

      Named servers and locations are sorted by their names. nginx uses the first server of an address by default. Add `default_server` to a `listen` directive to choose another one.

      Values are plain text, which Polyglot quotes where nginx needs it. nginx still replaces variables such as `$host` in them. `rewrites` and `access` keep the order of directives that nginx runs or tests one after the other.

      With `checkConfig.enable`, the build runs `gixy` and `nginx -t`. nginx stops at the first certificate, host name or file that only the target has, and the rest is then unchecked.

      Only `virtualHosts` connect nginx to `security.acme`. For a certificate that the settings use, set its `group` and `reloadServices` and let `nginx.service` start after it. Open the ports in the firewall yourself, and keep secrets out of the Nix store.
    '';
  };
}
