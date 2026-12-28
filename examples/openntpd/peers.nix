{
  services.openntpd.settings.directives = [
    { query = "192.0.2.1"; }
    {
      server = {
        address = "192.0.2.10";
        options = [{ weight = 3; } { trusted = true; }];
      };
    }
    { query = "2001:db8::1"; }
    { servers.address = "2001:db8::10"; }
  ];
}
