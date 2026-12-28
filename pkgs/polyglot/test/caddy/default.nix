{ package, ... }:
{
  scope = "global";
  option = "caddyfile";
  inputs = [ ];
  setup = ''
    export HOME=$TMPDIR
    fixtures=${package.src}/caddytest/integration/caddyfile_adapt
  '';
}
