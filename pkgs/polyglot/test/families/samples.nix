# freeze the measured keywords and alternatives independently of schema generation
{ lib, name }:
let
  booleans = fields: lib.genAttrs fields (_: [ true false ]);
  numbers = fields: lib.genAttrs fields (_: [ 30 3 1 0 ]);
  textOr = words: fields: lib.genAttrs fields (_:
    [{ text = "edge"; }] ++ lib.concatMap (word: [{ keyword = word; } { text = word; }]) words);
  bgp = booleans [
    "advertise-hostname"
    "allow-as-sets"
    "allow-bgp_local_pref"
    "allow-bgp_med"
    "bfd"
    "capabilities"
    "check-link"
    "confederation-member"
    "deterministic-med"
    "disable-after-error"
    "disable-rx"
    "enable-as4"
    "enable-enhanced-route-refresh"
    "enable-extended-messages"
    "enable-route-refresh"
    "enforce-first-as"
    "free-bind"
    "graceful-restart"
    "igp-metric"
    "interpret-communities"
    "long-lived-graceful-restart"
    "med-metric"
    "onlink"
    "passive"
    "path-metric"
    "prefer-older"
    "require-as4"
    "require-enhanced-route-refresh"
    "require-extended-messages"
    "require-graceful-restart"
    "require-hostname"
    "require-long-lived-graceful-restart"
    "require-roles"
    "require-route-refresh"
    "rr-client"
    "rs-client"
    "setkey"
    "strict-bind"
    "ttl-security"
  ] // numbers ([
    "allow-local-as"
    "confederation"
    "connect-delay-time"
    "connect-retry-time"
    "default-bgp_local_pref"
    "default-bgp_med"
    "dynamic-name-digits"
    "error-forget-time"
    "graceful-restart-time"
    "hold-time"
    "keepalive-time"
    "long-lived-stale-time"
    "max-graceful-restart-time"
    "max-long-lived-stale-time"
    "min-graceful-restart-time"
    "min-hold-time"
    "min-keepalive-time"
    "min-long-lived-stale-time"
    "multihop"
    "send-hold-time"
    "start-delay-time"
    "startup-hold-time"
  ] ++ lib.optional (name == "bird3") "tx-size-warning")
  // lib.genAttrs [ "interface" "dynamic-name" "password" ] (_: [ "uplink" ])
  // {
    authentication = [ "none" "md5" "ao" ];
    local-role = [ "peer" "provider" "customer" "rs_server" "rs_client" ];
    rr-cluster-id = [ "192.0.2.1" ];
    source-address = [ "192.0.2.10" ];
  };

  policy = [ "fail" "warn" "ignore" ];
  shared = booleans [
    "check-integrity"
    "check-sibling"
    "check-svcb"
    "check-wildcard"
    "notify-to-soa"
    "zero-no-soa-ttl"
  ] // numbers [
    "dnssec-loadkeys-interval"
    "max-records"
    "max-records-per-type"
    "max-transfer-idle-out"
    "max-transfer-time-out"
    "max-types-per-name"
    "notify-defer"
    "notify-delay"
    "sig-signing-nodes"
    "sig-signing-signatures"
    "sig-signing-type"
  ] // {
    check-dup-records = policy;
    check-mx = policy;
    check-mx-cname = policy;
    check-spf = [ "warn" "ignore" ];
    check-srv-cname = policy;
    forward = [ "first" "only" ];
    masterfile-format = [ "raw" "text" ];
    masterfile-style = [ "full" "relative" ];
    serial-update-method = [ "date" "increment" "unixtime" ];
  };
  options = shared // booleans [
    "allow-new-zones"
    "answer-cookie"
    "auth-nxdomain"
    "automatic-interface-scan"
    "dnssec-accept-expired"
    "empty-zones-enable"
    "flush-zones-on-shutdown"
    "ipv4only-enable"
    "match-mapped-addresses"
    "memstatistics"
    "message-compression"
    "minimal-any"
    "multi-master"
    "provide-ixfr"
    "querylog"
    "recursion"
    "request-expire"
    "request-ixfr"
    "request-nsid"
    "require-server-cookie"
    "resolver-use-dns64"
    "responselog"
    "reuseport"
    "root-key-sentinel"
    "send-cookie"
    "stale-answer-enable"
    "stale-cache-enable"
    "synth-from-dnssec"
    "trust-anchor-telemetry"
    "try-tcp-refresh"
    "zero-no-soa-ttl-cache"
  ] // numbers [
    "clients-per-query"
    "edns-udp-size"
    "fstrm-set-buffer-hint"
    "fstrm-set-flush-timeout"
    "fstrm-set-input-queue-size"
    "fstrm-set-output-notify-threshold"
    "fstrm-set-output-queue-size"
    "http-listener-clients"
    "http-port"
    "http-streams-per-connection"
    "https-port"
    "max-clients-per-query"
    "max-query-count"
    "max-query-restarts"
    "max-recursion-depth"
    "max-recursion-queries"
    "max-refresh-time"
    "max-retry-time"
    "max-rsa-exponent-size"
    "max-transfer-idle-in"
    "max-transfer-time-in"
    "max-udp-size"
    "min-refresh-time"
    "min-retry-time"
    "nocookie-udp-size"
    "notify-rate"
    "port"
    "recursive-clients"
    "resolver-query-timeout"
    "serial-query-rate"
    "sig0key-checks-limit"
    "sig0message-checks-limit"
    "startup-notify-rate"
    "tcp-advertised-timeout"
    "tcp-clients"
    "tcp-idle-timeout"
    "tcp-initial-timeout"
    "tcp-keepalive-timeout"
    "tcp-listen-queue"
    "tcp-receive-buffer"
    "tcp-reuse-timeout"
    "tcp-send-buffer"
    "tls-port"
    "transfer-message-size"
    "transfers-in"
    "transfers-out"
    "transfers-per-ns"
    "udp-receive-buffer"
    "udp-send-buffer"
    "update-quota"
    "v6-bias"
  ] // textOr [ "none" ] [
    "dnstap-version"
    "hostname"
    "pid-file"
    "session-keyfile"
    "version"
  ] // textOr [ "none" "hostname" ] [ "dnstap-identity" "server-id" ] // {
    cookie-algorithm = [ "siphash24" ];
    fstrm-set-output-queue-model = [ "mpsc" "spsc" ];
    qname-minimization = [ "strict" "relaxed" "disabled" "off" ];
    transfer-format = [ "many-answers" "one-answer" ];
  };
  primary = shared // booleans [ "inline-signing" "ixfr-from-differences" ]
    // { check-names = policy; };
in
if name == "bind" then {
  inherit options;
  "zone.primary" = primary;
} else {
  inherit bgp;
}
