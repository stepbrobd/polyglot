{
  options = {
    recursion = false;
    rate-limit.responses-per-second = 10;
  };

  acl.branch = [
    { negate.network = "192.0.2.9"; }
    { network = "192.0.2.0/24"; }
    { network = "2001:db8::/32"; }
  ];

  view = [
    {
      name = "staff";
      match-clients = [{ acl = "branch"; }];
      zone.primary."example.test".file = "${./example.test.zone}";
    }
  ];
}
