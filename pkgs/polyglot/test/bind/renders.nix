{ lib, runtime, schema }:
let
  evaluate = scope: (runtime { inherit lib schema scope; }).eval;
  staff = import ../../../../examples/bind/staff.nix;
  options = evaluate "options";
  pair = class: policy: { inherit class policy; };
  checkNames = entries: options [{ settings.check-names = entries; }];
in
{
  staff = evaluate "named" [{ settings = staff; }];
  file = (builtins.head staff.view).zone.primary."example.test".file;
  merged = options [
    {
      settings = {
        check-mx = "warn";
        disable-empty-zone = [ "a.example" ];
        recursion = lib.mkDefault true;
      };
    }
    {
      settings = {
        disable-empty-zone = lib.mkBefore [ "b.example" ];
        recursion = false;
      };
    }
  ];
  aliases = options [{
    settings = {
      check-names = [ (pair "master" "warn") (pair "response" "ignore") ];
      port = 0;
      recursion = true;
    };
  }];
  response = checkNames [ (pair "response" "warn") (pair "response" "fail") ];
  repeated = options [{ settings.disable-empty-zone = [ "a.example" "a.example" ]; }];
  duplicate = checkNames [ (pair "primary" "warn") (pair "primary" "fail") ];
  conflict = checkNames [ (pair "master" "warn") (pair "primary" "warn") ];
  zone = evaluate "zone.primary" [{ settings.check-names = "warn"; }];
  port = options [{ settings.port = 65534; }];
}
