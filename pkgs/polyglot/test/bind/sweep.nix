{ lib, schema, plan }:
let
  addr = "192.0.2.1";
  host = "test.example";
  remote = [{ server.address = addr; }];
  upstream = { addresses = remote; };
  zone.secondary.${host}.primaries = upstream;
  strings = {
    server-names = "ns.test";
    protocols = "TLSv1.3";
    endpoints = "/dns-query";
    category = "default_stderr";
    cds-digest-types = "SHA-256";
    disable-ds-digests = "SHA-256";
    disable-algorithms = "RSASHA256";
  };
  key = { name = host; rdata1 = 257; rdata2 = 3; rdata3 = 8; data = ""; };
  series = name: {
    match = [{ acl = "any"; }];
    dual-stack = remote ++ [{ host.name = "ns.test"; }];
    forwarder = [{ address = addr; }]; inherit remote;
    netaddr = [ addr ];
    ports = [{ port = 5300; } { range = { lower = 5301; upper = 5303; }; }];
    strings = [ (strings.${name} or host) ];
    quoted = [ (strings.${name} or host) ];
    "items.catz-tuple" = [{ name = host; default-primaries = upstream; }];
    "items.rpz-tuple" = [{ name = host; policy.action = "passthru"; }];
    "items.dnsseckey" = [ key ];
    "items.managedkey" = [ (key // { name = "initial.test"; anchortype = "initial-key"; }) ];
    "items.dnstap_value" = [{ type = "all"; }];
    "items.rrsetorderingelement" = [{ order = "order"; ordering = "random"; }];
    "items.kaspkey" = [{ role = "csk"; storage.store = "key-store"; lifetime = "unlimited"; algorithm = "ECDSAP256SHA256"; }];
  };
  # public parser samples, including the empty string and an all-zero cookie
  values = {
    include = "/dev/null";
    edns-udp-size = 1232;
    max-udp-size = 1232;
    nocookie-udp-size = 1232;
    edns-version = 0;
    fstrm-set-buffer-hint = 8192;
    fstrm-set-input-queue-size = 512;
    max-rsa-exponent-size = 0;
    slip = 2;
    sig-signing-type = 65534;
    max-ixfr-ratio = "60%";
    severity = "debug";
    signatures-validity = "20d";
    signatures-validity-dnskey = "20d";
    cookie-secret = "00000000000000000000000000000000";
    secret = "";
    algorithm = "hmac-sha256";
    session-keyalg = "hmac-sha256";
    preferred-glue = "A";
    recursion = true;
    key-directory = ".";
    notify = "explicit";
    masterfile-format = "text";
    directory = ".";
    database = "rbt";
    suffix = "::";
    cipher-suites = "TLS_AES_256_GCM_SHA384";
    ciphers = "DEFAULT";
    pkcs11-uri = "pkcs11:object=example";
  };
  value = name: arg: values.${name} or {
    boolean = false;
    integer = if arg.name == "block-size" then 128 else 30;
    escaped = { category = "default"; keys = "key"; dnssec-policy = "none"; }.${name} or host;
    enum = builtins.head arg.tokens;
    word = "30";
    lexeme = { low = "0.1"; high = "0.3"; discount = "0.75"; }.${arg.name} or "30";
    braced = " data; ";
    ip = if name == "dns64" then "64:ff9b::/96" else if (arg.family or 4) == 6 then "2001:db8::1" else addr;
    variant =
      if lib.length schema.scopes.${arg.scope} > 1 && (all arg.scope) ? endpoint
      then { inherit (all arg.scope) endpoint; }
      else (all arg.scope).endpoint or (if arg.scope == "update" then { local = true; } else { text = host; });
    series = (series name).${arg.scope};
    block = all arg.scope;
  }.${arg.kind};

  # supply required arguments through the generated Nix option shape
  field = scope: f:
    let
      inherit (f) name;
      inline = plan.${scope}.fields.${name}.inline or null;
      required = builtins.filter (a: !(a ? optional) && a.name != (f.identity or null)) f.args;
      args = lib.listToAttrs (map (a: lib.nameValuePair a.name (value name a)) required);
      body =
        if name == "continue" then { file = builtins.toFile "next.inc" "include"; tail = [{ text = "/dev/null"; }]; }
        else if f.args == [ ] then true
        else if inline == null then args else if builtins.length required == 1
        then args.${inline} else args.${inline} // removeAttrs args [ inline ];
    in
    lib.nameValuePair name (if f ? identity then { ${name} = body; }
    else if f.cardinality == "many" then [ body ] else body);
  all = scope: lib.listToAttrs (map (field scope)
    (builtins.filter (f: !(plan.${scope}.fields.${f.name} ? path)) schema.scopes.${scope}));

  named = all "named";
  server = scope:
    let fields = all "${scope}.server"; in [
      (lib.filterAttrs (n: _: !lib.hasSuffix "-v6" n) fields // { prefix = addr; })
      (lib.filterAttrs (n: _: lib.hasSuffix "-v6" n) fields // { prefix = "2001:db8::1"; })
    ];
  view = all "view";
  channel = all "named.logging.channel";
  channels = [ "file" "null" "stderr" "syslog" ];
  controls = all "named.controls";

  # split conflicting zone options across the top level and separate views
  viewZones = {
    primary = { inherit (all "zone.primary") update-policy; dlz = host; };
    secondary = { masters = upstream; dlz = host; };
    mirror.masters = upstream;
    forward = { };
    hint.file = "db.hint";
    stub.masters = upstream;
    redirect = { masters = upstream; dlz = host; };
    static-stub.server-addresses = [ addr ];
  };
  zoneName = kind: if builtins.elem kind [ "mirror" "hint" "redirect" ] then "." else host;
  zoneView = kind: body: {
    name = kind;
    zone.${kind}.${zoneName kind} = body;
    inherit (view) dlz;
  };
  # the same zone fields when an included file chooses the discriminator
  included = kind: body: {
    zone.block = [
      (body // {
        name = zoneName kind;
        include = [ (builtins.toFile "type-${kind}.inc" "type ${kind};") ] ++ (body.include or [ ]);
      })
    ];
  };
  zones = lib.mapAttrs'
    (kind: _: lib.nameValuePair "zone-${kind}" {
      zone.${kind}.${zoneName kind} = removeAttrs (all "zone.${kind}") [ "masters" "dlz" "update-policy" ]
        // lib.optionalAttrs (kind == "secondary") { inline-signing = true; };
    })
    viewZones;
in
zones // lib.mapAttrs'
  (name: settings:
    let kind = lib.removePrefix "zone-" name;
    in lib.nameValuePair "included-${kind}" (included kind settings.zone.${kind}.${zoneName kind})
  )
  zones // {
  indirect.view = lib.mapAttrsToList
    (kind: body: (included kind body) // {
      name = kind;
      inherit (view) dlz;
    })
    viewZones;
  global = removeAttrs named [ "options" "view" "managed-keys" ] // {
    controls = [ (removeAttrs controls [ "unix" ]) ];
    server = server "named";
    logging = named.logging // {
      channel = map (name: removeAttrs channel (lib.remove name channels) // { inherit name; }) channels;
    };
  };
  options = { inherit (named) options managed-keys; inherit zone; };
  views = {
    options = { inherit (named.options) dnstap-output; };
    view = [
      (removeAttrs view [ "managed-keys" ] // { name = "first"; inherit zone; server = server "view"; })
      { inherit (view) managed-keys; name = "second"; zone.in-view.${host} = all "zone.in-view" // { view = "first"; }; }
    ] ++ lib.mapAttrsToList zoneView viewZones;
  };
  unix.controls = [{ inherit (controls) unix; }];
}
