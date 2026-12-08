{ lib, ... }:

{
  imports = [
    ./base.nix

    ../../programs/fuzzel.nix
    ../../programs/waybar.nix

    ../../services/awww.nix
    ../../services/mako.nix
    ../../services/swayidle.nix
    ../../services/swaylock.nix
    ../../services/wlsunset.nix
  ];

  # We use different geometry settings between bare settings and shell.
  # Since we can't easily redefine window-rules, this is set here instead.
  wayland.windowManager.niri = {
    settings = {
      _children = lib.mkBefore [
        {
          window-rule = {
            clip-to-geometry = true;
            geometry-corner-radius = 4.0;
          };
        }
      ];
    };
  };
}
