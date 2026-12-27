{
  services.bird.settings.protocol.bgp.transit4 = {
    neighbor.as = 64513;
    hold-time = 30;
    passive = true;
    ipv4.export = "none";
  };
}
