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
    runtimeInputs = [ pkgs.mpvpaper ];
    text = ''
      pidFile="''${XDG_RUNTIME_DIR:-/tmp}/screensaver-''${UID}.pid"
      shopt -s nullglob
      clips=("${clipDir}"/*.mp4 "${clipDir}"/*.webm "${clipDir}"/*.mkv)
      stop() {
        if [ -r "$pidFile" ]; then
          local pid
          pid="$(<"$pidFile")"
          rm -f "$pidFile"
          if [ -n "$pid" ]; then
            kill "$pid" 2>/dev/null || true
          fi
        fi
      }
      case "''${1:-}" in
        start)
          if [ "''${#clips[@]}" -eq 0 ]; then
            exit 0
          fi
          stop
          clip="''${clips[RANDOM % ''${#clips[@]}]}"
          mpvpaper -f -l overlay -o "no-audio --loop-file=inf --panscan=1.0" ALL "$clip" &
          pid=$!
          echo "$pid" > "$pidFile"
          wait "$pid" || true
          if [ -r "$pidFile" ] && [ "$(<"$pidFile")" = "$pid" ]; then
            rm -f "$pidFile"
          fi
          ;;
        stop)
          stop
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
