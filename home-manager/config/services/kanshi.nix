{ config, lib, ... }:

let
  cfg = config.services.kanshi;
  awwwCfg = config.services.awww;
  defaultExec = lib.optional awwwCfg.enable "${lib.getExe awwwCfg.package} restore";

  swaycfg = config.wayland.windowManager.sway;

  niricfg = config.wayland.windowManager.niri;
in
{
  services.kanshi = {
    enable = true;

    settings = [
      {
        # Home
        output = {
          alias = "aw3225qf";
          adaptiveSync = true;
          criteria = "Dell Inc. AW3225QF 13T4YZ3";
          mode = "3840x2160@240Hz";
          position = "0,0";
          scale = 1.25;
        };
      }
      {
        # Portable monitor
        output = {
          alias = "pa148";
          criteria = "ASUSTek COMPUTER INC ASUS PA148 N9LMTF061468";
          mode = "1920x1080@60Hz";
          scale = 1.25;
        };
      }
      {
        # Work
        output = {
          alias = "u3425we";
          criteria = "Dell Inc. DELL U3425WE 7WWR3Z3";
          mode = "3440x1440@120Hz";
          position = "0,0";
          adaptiveSync = true;
          scale = 1.0;
        };
      }
      {
        profile = {
          name = "aw3225qf";
          outputs = [ { criteria = "$aw3225qf"; } ];
          exec = defaultExec;
        };
      }
      {
        profile = {
          name = "pa148";
          outputs = [ { criteria = "$pa148"; } ];
          exec = defaultExec;
        };
      }
      {
        profile = {
          name = "u3425we";
          outputs = [ { criteria = "$u3425we"; } ];
          exec = defaultExec;
        };
      }
    ];
  };

  systemd.user.services.kanshi.Service = lib.mkIf cfg.enable { Slice = lib.mkDefault "app.slice"; };

  wayland.windowManager.sway = lib.mkIf (cfg.enable && swaycfg.enable) {
    config = {
      keybindings = {
        "${swaycfg.config.modifier}+Alt+F10" = "${lib.getExe' cfg.package "kanshictl"} reload";
      };
    };
  };

  wayland.windowManager.niri = lib.mkIf (cfg.enable && niricfg.enable) {
    settings = {
      binds = {
        "Mod+Alt+F10".spawn = [
          "${lib.getExe' cfg.package "kanshictl"}"
          "reload"
        ];
      };
    };
  };
}
