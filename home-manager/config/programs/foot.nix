{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.foot;

  swaycfg = config.wayland.windowManager.sway;

  niricfg = config.wayland.windowManager.niri;

  fuzzelcfg = config.programs.fuzzel;

  fontcfg = config.home.fonts;

  footLauncher = config.lib.home.wrapLauncher cfg.package;
in
{
  programs.foot = {
    enable = true;

    settings = {
      main = {
        term = "xterm-256color";
        font = "${fontcfg.terminal.monospace}:size=${toString fontcfg.terminal.size}";
        bold-text-in-bright = "yes";
        dpi-aware = "no";
      };
    };
  };

  wayland.windowManager.sway = lib.mkIf (cfg.enable && swaycfg.enable) {
    config = {
      terminal = footLauncher;
      keybindings = {
        "${swaycfg.config.modifier}+Return" = "exec ${footLauncher}";
      };
    };
  };

  wayland.windowManager.niri = lib.mkIf (cfg.enable && niricfg.enable) {
    settings = {
      binds = {
        "Mod+T".spawn = [ "${footLauncher}" ];
      };
    };
  };

  programs.fuzzel = lib.mkIf (cfg.enable && fuzzelcfg.enable) {
    settings = {
      main = {
        terminal = lib.getExe cfg.package;
      };
    };
  };
}
