{
  config,
  lib,
  pkgs,
  ...
}:

let
  noctaliaCfg = config.programs.noctalia;

  swayidlecfg = config.services.swayidle;

  clipDir = "${config.home.homeDirectory}/Videos/Aerial";

  screensaver = pkgs.writeShellApplication {
    name = "screensaver";
    runtimeInputs = [
      pkgs.mpvpaper
      pkgs.procps
    ];
    text = ''
      shopt -s nullglob
      clips=("${clipDir}"/*.mp4 "${clipDir}"/*.webm "${clipDir}"/*.mkv)
      case "''${1:-}" in
        start)
          if [ "''${#clips[@]}" -eq 0 ]; then
            exit 0
          fi
          pkill -x mpvpaper || true
          clip="''${clips[RANDOM % ''${#clips[@]}]}"
          exec mpvpaper -f -l overlay -o "no-audio --loop-file=inf --panscan=1.0" ALL "$clip"
          ;;
        stop)
          pkill -x mpvpaper || true
          ;;
      esac
    '';
  };
in
{
  home.packages = [ pkgs.mpvpaper ];

  programs.noctalia = lib.mkIf noctaliaCfg.enable {
    settings.idle = {
      behavior_order = lib.mkOrder 600 [ "screensaver" ];
      behavior.screensaver = {
        action = "command";
        command = "${lib.getExe screensaver} start";
        resume_command = "${lib.getExe screensaver} stop";
        enabled = true;
        timeout = 180;
      };
    };
  };

  services.swayidle = lib.mkIf swayidlecfg.enable {
    timeouts = [
      {
        timeout = 180;
        command = "${lib.getExe screensaver} start";
        resumeCommand = "${lib.getExe screensaver} stop";
      }
    ];
  };
}
