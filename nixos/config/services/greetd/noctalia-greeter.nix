{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.displayManager.noctalia-greeter;

  # noctalia-greeter-session moves XDG_RUNTIME_DIR to /tmp/noctalia-runtime-<uid>.
  # Applications that expect the greeter's Wayland socket in /run/user/<uid>
  # (such as RustDesk) cannot find it there, so keep the PAM runtime directory.
  session = pkgs.writeShellScript "noctalia-greeter-session" ''
    export XDG_RUNTIME_DIR="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
    export GREETER_BIN=${lib.getExe' cfg.package "noctalia-greeter"}
    export WLR_LOG="''${WLR_LOG:-error}"
    unset WAYLAND_DISPLAY
    exec >/dev/null 2>&1
    exec ${lib.getExe' pkgs.dbus "dbus-run-session"} -- \
      ${lib.getExe' cfg.package "noctalia-greeter-compositor"} -- "$@"
  '';
in
{
  imports = [ ./base.nix ];

  services.displayManager.noctalia-greeter = {
    enable = true;
    passwordlessSyncUsers = lib.attrNames (
      lib.filterAttrs (_: user: user.isNormalUser) config.users.users
    );
  };

  services.greetd.settings.default_session.command =
    "${session} ${lib.escapeShellArgs cfg.extraArgs}";

  home-manager.sharedModules = [
    { programs.noctalia.settings.shell.greeter_sync.auto_sync = true; }
  ];
}
