{ package, ... }:
{
  scope = "global";
  inputs = [ ];
  setup = ''
    export HOME=$TMPDIR
    fixtures=${package.src}/caddytest/integration/caddyfile_adapt
  '';
}
