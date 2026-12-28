{ base, lib, query, rejects, root, schema, session }:
let
  defaults = (import ../../../../examples/bird/defaults.nix).services.bird;
  debug = v: query [{ settings = base; } { settings.protocol.bgp.monitored = session; } { settings = v; }];
  global = query [
    defaults
    { settings = base; }
    {
      settings = {
        updates = [{ debug-protocols = "all"; }];
        protocol.bgp = {
          monitored = session;
          normal = session // { neighbor = { address = "192.0.2.12"; as = 64514; }; };
        };
        order = [
          "router-id"
          "hostname"
          { define = "RESTART_WAIT"; }
          "graceful-restart-wait"
          "log"
          "log"
          { protocol.device = "links"; }
          "updates"
          { protocol.bgp = "monitored"; }
          "debug.protocols"
          { protocol.bgp = "normal"; }
        ];
      };
    }
  ];
  inherit (root.syntax) build list;
  inherit (build) cli_opts cli_opts_begin cli_opts_block constant expr expr_us log_cat term timeformat_spec;
  current = build ? latency_debug_mask;
  iface = build.iface_patt_node.iface-patt-node-init build.iface_patt_node_init.empty
    build.iface_negate.empty
    (build.iface_patt_node_body."text(text)" ''"wan*"'');
  settings = {
    router-id-from = build.iface_patt.iface-patt-init build.iface_patt_init.empty (list.iface_patt_list [ iface ]);
    protocol.device.links = { };
    threads = 2;
    debug = {
      channels = "off";
      tables = "all";
      commands = 1;
      latency = if current then "all" else true;
      latency-limit.ms = 500;
    } // lib.optionalAttrs current { show-route = "off"; };
    watchdog = {
      warning.ms = 900;
      timeout.expression = expr_us.s (expr.num "5");
    };
    eval = [ (term.constant (constant.num "1")) ];
    cli = [{
      socket = "/run/bird/observer.ctl";
      options = cli_opts."{}" cli_opts_begin.empty (cli_opts_block.restrict cli_opts_block.empty);
    }];
    log = [{
      destination = "stderr";
      mask = build.log_mask."{}" (list.log_mask_list [ log_cat.error log_cat.warning ]);
    }];
    mrtdump = "/var/lib/bird/updates.mrt";
    mrtdump-protocols = "off";
    timeformat = [
      { target = "log"; format = timeformat_spec.iso-long-ms; }
      { target = "route"; format = timeformat_spec.iso-short; }
    ];
  } // lib.optionalAttrs current { filter-stacks = { values = 256; execution = 64; }; };
  timers = debug {
    define.WARNING = 4294967;
    watchdog.warning.ms.symbol = "WARNING";
    watchdog.timeout.ms = 1001;
    debug.latency-limit.us = 4294967295;
    table.ipv4.cache.gc-period.s = 3600;
  };
  additional = query [{ inherit settings; }];
  bad = v: rejects (root.render v);
  socket = n: {
    cli = [ (builtins.head settings.cli // { socket = lib.concatStrings (lib.replicate n "s"); }) ];
  };
  names = map (x: x.form) (global.document.items ++ additional.document.items);
in
assert lib.all (f: !(lib.hasPrefix "global-" f.name) || builtins.elem ("root." + f.name) names) schema.scopes.root;
assert (debug { updates = [{ debug-protocols = "all"; }]; }).text == (debug { debug.protocols = "all"; }).text;
assert global.resolved.membership.value == [ "monitored" "normal" ];
assert additional.resolved.membership.value == [ ];
assert bad { watchdog.warning.ms = 4294968; };
assert bad { define.WARNING = 4294968; watchdog.warning.ms.symbol = "WARNING"; };
assert bad { debug.latency-limit.s = 4295; };
assert bad { watchdog.timeout = { ms = 1000; s = 1; }; };
assert bad { table.ipv4.cache.gc-period.s = 3601; };
assert bad { table.ipv4.cache.gc-period.us = 0; };
assert bad { define.PERIOD = 0; table.ipv4.cache.gc-period.ms.symbol = "PERIOD"; };
assert !(bad { watchdog.timeout.s = 0; table.ipv4.cache.gc-period.us = 1; });
assert bad { debug.commands = 2147483648; };
assert bad (socket 0) && bad (socket 108) && !(bad (socket 107));
assert bad { log = [{ destination = "stderr"; mask = "{ trace"; }]; };
assert bad { graceful-restart-wait.symbol = "MISSING"; };
assert bad { debug.protocols = "all"; updates = [{ debug-protocols = "off"; }]; };
assert !current || (bad { threads = 0; } && bad { filter-stacks = { values = 15; execution = 64; }; }
  && bad { filter-stacks = { values = 256; execution = 65536; }; });
{ inherit global additional timers; }
