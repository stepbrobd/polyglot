{ pkgsFinal, ... }:
{
  scope = "directive";
  inputs = [ pkgsFinal.bison ];
  setup = ''
    stock=${pkgsFinal.openntpd_nixos}/bin/ntpd
  '';
}
