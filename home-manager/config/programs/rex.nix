{ lib, pkgs, ... }:

{
  programs.rex.enable = true;
  services.rex = lib.mkIf pkgs.stdenv.isLinux { enable = true; };
}
