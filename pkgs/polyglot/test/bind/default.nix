{ pkgsFinal, ... }:
{
  scope = "zone.primary";
  families = true;
  inputs = [ pkgsFinal.python3 ];
}
