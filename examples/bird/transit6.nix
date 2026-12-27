{
  services.bird.settings = {
    template.bgp.upstream.hold-time = 30;
    protocol.bgp.transit6 = {
      neighbor.as = 64513;
      ipv4.export = "none";
      ipv6.export = "none";
    };
  };
}
