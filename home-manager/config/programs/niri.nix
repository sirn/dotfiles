{
  lib,
  config,
  pkgs,
  ...
}:

let
  cfg = config.wayland.windowManager.niri;

  floating = matchProps: {
    match._props = matchProps;
    open-floating = true;
  };
in
{
  wayland.windowManager.niri = {
    enable = true;

    package = config.lib.nixGL.wrap pkgs.niri;

    settings = {
      screenshot-path = "${config.home.homeDirectory}/Desktop/Screenshot from %Y-%m-%d %H-%M-%S.png";

      prefer-no-csd = { };

      layout = {
        gaps = 8;
        always-center-single-column = { };
        focus-ring = {
          width = 4; # focus-ring + gap should be 12
        };
      };

      cursor = {
        hide-when-typing = { };
        xcursor-theme = config.gtk.cursorTheme.name;
        xcursor-size = config.gtk.cursorTheme.size;
      };

      xwayland-satellite = {
        path = lib.getExe cfg.xwaylandSatellitePackage;
      };

      input = {
        focus-follows-mouse = { };

        keyboard = {
          xkb = {
            options = "ctrl:nocaps";
          };
        };

        touchpad = {
          natural-scroll = { };
        };
      };

      binds = {
        # Basic keybindings
        "Mod+Shift+Slash".show-hotkey-overlay = { };

        # System volume controls
        "XF86AudioRaiseVolume".spawn = [
          "${pkgs.wireplumber}/bin/wpctl"
          "set-volume"
          "@DEFAULT_AUDIO_SINK@"
          "0.1+"
        ];
        "XF86AudioLowerVolume".spawn = [
          "${pkgs.wireplumber}/bin/wpctl"
          "set-volume"
          "@DEFAULT_AUDIO_SINK@"
          "0.1-"
        ];
        "XF86AudioMute".spawn = [
          "${pkgs.wireplumber}/bin/wpctl"
          "set-mute"
          "@DEFAULT_AUDIO_SINK@"
          "toggle"
        ];
        "XF86AudioMicMute".spawn = [
          "${pkgs.wireplumber}/bin/wpctl"
          "set-mute"
          "@DEFAULT_AUDIO_SOURCE@"
          "toggle"
        ];

        # Brightness controls
        "XF86MonBrightnessUp".spawn = [
          "${lib.getExe pkgs.brightnessctl}"
          "--class=backlight"
          "set"
          "+10%"
        ];
        "XF86MonBrightnessDown".spawn = [
          "${lib.getExe pkgs.brightnessctl}"
          "--class=backlight"
          "set"
          "10%-"
        ];

        # Overview
        "Mod+O".toggle-overview = { };

        # Window management
        "Mod+Q".close-window = { };

        # Focus navigation
        "Mod+Left".focus-column-left = { };
        "Mod+Down".focus-window-down = { };
        "Mod+Up".focus-window-up = { };
        "Mod+Right".focus-column-right = { };
        "Mod+H".focus-column-left = { };
        "Mod+J".focus-window-down = { };
        "Mod+K".focus-window-up = { };
        "Mod+L".focus-column-right = { };

        # Move windows/columns
        "Mod+Ctrl+Left".move-column-left = { };
        "Mod+Ctrl+Down".move-window-down = { };
        "Mod+Ctrl+Up".move-window-up = { };
        "Mod+Ctrl+Right".move-column-right = { };
        "Mod+Ctrl+H".move-column-left = { };
        "Mod+Ctrl+J".move-window-down = { };
        "Mod+Ctrl+K".move-window-up = { };
        "Mod+Ctrl+L".move-column-right = { };

        # Focus/move to first/last column
        "Mod+Home".focus-column-first = { };
        "Mod+End".focus-column-last = { };
        "Mod+Ctrl+Home".move-column-to-first = { };
        "Mod+Ctrl+End".move-column-to-last = { };

        # Monitor focus
        "Mod+Shift+Left".focus-monitor-left = { };
        "Mod+Shift+Down".focus-monitor-down = { };
        "Mod+Shift+Up".focus-monitor-up = { };
        "Mod+Shift+Right".focus-monitor-right = { };
        "Mod+Shift+H".focus-monitor-left = { };
        "Mod+Shift+J".focus-monitor-down = { };
        "Mod+Shift+K".focus-monitor-up = { };
        "Mod+Shift+L".focus-monitor-right = { };

        # Move column to monitor
        "Mod+Shift+Ctrl+Left".move-column-to-monitor-left = { };
        "Mod+Shift+Ctrl+Down".move-column-to-monitor-down = { };
        "Mod+Shift+Ctrl+Up".move-column-to-monitor-up = { };
        "Mod+Shift+Ctrl+Right".move-column-to-monitor-right = { };
        "Mod+Shift+Ctrl+H".move-column-to-monitor-left = { };
        "Mod+Shift+Ctrl+J".move-column-to-monitor-down = { };
        "Mod+Shift+Ctrl+K".move-column-to-monitor-up = { };
        "Mod+Shift+Ctrl+L".move-column-to-monitor-right = { };

        # Workspace navigation
        "Mod+Page_Down".focus-workspace-down = { };
        "Mod+Page_Up".focus-workspace-up = { };
        "Mod+U".focus-workspace-down = { };
        "Mod+I".focus-workspace-up = { };
        "Mod+Ctrl+Page_Down".move-column-to-workspace-down = { };
        "Mod+Ctrl+Page_Up".move-column-to-workspace-up = { };
        "Mod+Ctrl+U".move-column-to-workspace-down = { };
        "Mod+Ctrl+I".move-column-to-workspace-up = { };

        # Move workspace
        "Mod+Shift+Page_Down".move-workspace-down = { };
        "Mod+Shift+Page_Up".move-workspace-up = { };
        "Mod+Shift+U".move-workspace-down = { };
        "Mod+Shift+I".move-workspace-up = { };

        # Workspace switching by number
        "Mod+1".focus-workspace = 1;
        "Mod+2".focus-workspace = 2;
        "Mod+3".focus-workspace = 3;
        "Mod+4".focus-workspace = 4;
        "Mod+5".focus-workspace = 5;
        "Mod+6".focus-workspace = 6;
        "Mod+7".focus-workspace = 7;
        "Mod+8".focus-workspace = 8;
        "Mod+9".focus-workspace = 9;
        "Mod+Ctrl+1".move-column-to-workspace = 1;
        "Mod+Ctrl+2".move-column-to-workspace = 2;
        "Mod+Ctrl+3".move-column-to-workspace = 3;
        "Mod+Ctrl+4".move-column-to-workspace = 4;
        "Mod+Ctrl+5".move-column-to-workspace = 5;
        "Mod+Ctrl+6".move-column-to-workspace = 6;
        "Mod+Ctrl+7".move-column-to-workspace = 7;
        "Mod+Ctrl+8".move-column-to-workspace = 8;
        "Mod+Ctrl+9".move-column-to-workspace = 9;

        # Column management
        "Mod+BracketLeft".consume-or-expel-window-left = { };
        "Mod+BracketRight".consume-or-expel-window-right = { };
        "Mod+Comma".consume-window-into-column = { };
        "Mod+Period".expel-window-from-column = { };

        # Window sizing and layout
        "Mod+R".switch-preset-column-width = { };
        "Mod+Shift+R".switch-preset-window-height = { };
        "Mod+Ctrl+R".reset-window-height = { };
        "Mod+F".maximize-column = { };
        "Mod+Shift+F".fullscreen-window = { };
        "Mod+Ctrl+F".expand-column-to-available-width = { };
        "Mod+C".center-column = { };
        "Mod+Ctrl+C".center-visible-columns = { };

        # Width adjustments
        "Mod+Minus".set-column-width = "-10%";
        "Mod+Equal".set-column-width = "+10%";

        # Height adjustments
        "Mod+Shift+Minus".set-window-height = "-10%";
        "Mod+Shift+Equal".set-window-height = "+10%";

        # Floating window toggle
        "Mod+V".toggle-window-floating = { };
        "Mod+Shift+V".switch-focus-between-floating-and-tiling = { };

        # Column tabbed display
        "Mod+W".toggle-column-tabbed-display = { };

        # Screenshots
        "Print".screenshot = { };
        "Ctrl+Print".screenshot-screen = { };
        "Alt+Print".screenshot-window = { };

        # System control
        "Mod+Escape".toggle-keyboard-shortcuts-inhibit = { };
        "Mod+Shift+E".quit = { };
        "Ctrl+Alt+Delete".quit = { };
        "Mod+Shift+P".power-off-monitors = { };
      };

      _children = [
        # MPV
        { window-rule = floating { app-id = "mpv"; }; }

        # PAVUcontrol
        { window-rule = floating { app-id = "pavucontrol"; }; }

        # Dolphin
        {
          window-rule = floating {
            app-id = "org.kde.dolphin";
            title = "Moving.*";
          };
        }
        {
          window-rule = floating {
            app-id = "org.kde.dolphin";
            title = "Copying.*";
          };
        }

        # Portals
        { window-rule = floating { app-id = "org.freedesktop.impl.portal.*"; }; }

        # Google Chrome
        {
          window-rule = floating {
            app-id = "google-chrome";
            title = "Picture in picture";
          };
        }

        # Firefox
        {
          window-rule = floating {
            app-id = "firefox";
            title = "Picture-in-Picture";
          };
        }
        {
          window-rule = floating {
            app-id = "firefox";
            title = "Firefox - Sharing Indicator";
          };
        }

        # Looking Glass
        {
          window-rule = {
            match._props.app-id = "looking-glass-client";
            open-fullscreen = true;
          };
        }
      ];
    };
  };

  # Nix don't install services if the package is installed through Home Manager due to
  # lib/systemd/user vs config/systemd/user difference. This needs to be created manually
  # based on ${cfg.package}/lib/systemd/user/niri.service.
  #
  # Note: intentionally hard-coding graphical-session.target for consistency with
  # graphical-session-pre.target.
  systemd.user.services.niri = lib.mkIf (cfg.enable && cfg.systemd.enable) {
    Unit = {
      Description = "A scrollable-tiling Wayland compositor";
      BindsTo = [ "graphical-session.target" ];

      Before = [
        "graphical-session.target"
      ]
      ++ lib.optional config.xdg.autostart.enable [ "xdg-desktop-autostart.target" ];

      After = [ "graphical-session-pre.target" ];
      Wants = [
        "graphical-session-pre.target"
      ]
      ++ lib.optional config.xdg.autostart.enable [ "xdg-desktop-autostart.target" ];

      # Avoid killing Niri session.
      X-RestartIfChanged = false;
    };

    Service = {
      Slice = "session.slice";
      Type = "notify";
      ExecStart = "${cfg.package}/bin/niri --session";
    };
  };

  systemd.user.targets.niri-shutdown = lib.mkIf (cfg.enable && cfg.systemd.enable) {
    Unit = {
      Description = "Shutdown running niri session";
      DefaultDependencies = false;
      StopWhenUnneeded = true;
      Conflicts = [
        "graphical-session.target"
        "graphical-session-pre.target"
      ];
      After = [
        "graphical-session.target"
        "graphical-session-pre.target"
      ];
    };
  };
}
