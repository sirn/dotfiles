{ pkgs, ... }:
let
  caches = import ../../../lib/caches.nix;
in
{
  nix.channel.enable = false;

  nix.package = pkgs.nixVersions.latest;

  nix.nixPath = [ "nixpkgs=${pkgs.path}" ];

  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    substituters = caches.substituters;
    trusted-public-keys = caches.trusted-public-keys;
    trusted-users = [
      "root"
      "sirn"
    ];
  };

  nix.gc = {
    automatic = true;
    options = "--delete-older-than 7d";
  };
}
