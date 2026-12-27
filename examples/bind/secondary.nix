{
  remote-servers.upstream.addresses = [
    { server = { address = "192.0.2.1"; port = 5353; }; }
    { server.address = "2001:db8::1"; }
  ];

  zone.secondary."mirror.test" = {
    primaries.addresses = [{ group = { name = "upstream"; tls = "ephemeral"; }; }];
    allow-transfer = {
      port = 53;
      transport = "tcp";
      aml = [{ acl = "none"; }];
    };
  };

  zone.forward."recursive.test" = {
    forward = "only";
    forwarders.addresses = [{ server = { address = "2001:db8::2"; port = 5353; }; }];
  };
}
