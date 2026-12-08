{
  theme,
  config,
  lib,
  ...
}:

let
  semantic = theme.semantic;
in
lib.mkIf config.wayland.windowManager.niri.enable {
  wayland.windowManager.niri.settings.layout.focus-ring = {
    active-color = "${semantic.focus.bg}99";
    inactive-color = "${semantic.inactive.bg}99";
    urgent-color = semantic.urgent.bg;
  };
}
