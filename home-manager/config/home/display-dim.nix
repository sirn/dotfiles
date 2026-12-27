{
  config,
  lib,
  pkgs,
  ...
}:

let
  noctaliaCfg = config.programs.noctalia;

  swayidlecfg = config.services.swayidle;

  dimDisplay = pkgs.writeShellApplication {
    name = "display-dim";
    runtimeInputs = [
      pkgs.brightnessctl
      pkgs.coreutils
    ];
    text = ''
      state="''${XDG_RUNTIME_DIR:?}/display-dim-brightness"
      case "''${1:-}" in
        dim)
          if [ ! -e "$state" ]; then
            brightnessctl --class=backlight get > "$state"
          fi
          current=$(cat "$state")
          target=$(( current * 30 / 100 ))
          if [ "$target" -lt 1 ]; then
            target=1
          fi
          brightnessctl --class=backlight set "$target" --quiet
          ;;
        restore)
          if [ -e "$state" ]; then
            brightnessctl --class=backlight set "$(cat "$state")" --quiet
            rm -f "$state"
          fi
          ;;
      esac
    '';
  };
in
{
  programs.noctalia = lib.mkIf noctaliaCfg.enable {
    settings.idle = {
      behavior_order = lib.mkOrder 500 [ "dim" ];
      behavior.dim = {
        action = "command";
        command = "${lib.getExe dimDisplay} dim";
        resume_command = "${lib.getExe dimDisplay} restore";
        enabled = true;
        timeout = 120;
      };
    };
  };

  services.swayidle = lib.mkIf swayidlecfg.enable {
    timeouts = [
      {
        timeout = 120;
        command = "${lib.getExe dimDisplay} dim";
        resumeCommand = "${lib.getExe dimDisplay} restore";
      }
    ];
  };
}
