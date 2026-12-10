{
  config,
  lib,
  pkgs,
  ...
}:

let
  jsonFormat = pkgs.formats.json { };
  rexBin = lib.getExe config.programs.rex.package;

  # Bake the full guide from `rex skill show` into SKILL.md at build time so it
  # stays pinned to the installed package without running `rex skill setup`.
  rexSkillSet = pkgs.runCommand "rex-skill" { } ''
    mkdir -p "$out/rex"
    cat > "$out/rex/SKILL.md" <<'EOF'
    ---
    name: rex
    description: Use the rex CLI to manage Rex sessions, open tabs, arrange panes, run commands, inspect terminal output, and control connected Rex apps.
    ---
    EOF
    "${rexBin}" skill show >> "$out/rex/SKILL.md"
  '';

  mkSessionStartHook =
    agent: extra:
    {
      type = "command";
      command = "/bin/sh -c '${rexBin} __internal session-start --agent ${agent} --feature-session-naming=false 2>/dev/null || true'";
      timeout = 5;
    }
    // extra;
in
{
  programs.rex.enable = true;
  services.rex = lib.mkIf pkgs.stdenv.hostPlatform.isLinux { enable = true; };

  agents.skillSets.rex = rexSkillSet;

  programs.claude-code.settings.hooks.SessionStart = lib.mkIf config.programs.claude-code.enable [
    { hooks = [ (mkSessionStartHook "claude" { }) ]; }
  ];

  xdg.configFile."codex/hooks.json" = lib.mkIf config.programs.codex.enable {
    source = jsonFormat.generate "codex-hooks.json" {
      hooks.SessionStart = [
        { hooks = [ (mkSessionStartHook "codex" { statusMessage = "Loading Rex terminal context"; }) ]; }
      ];
    };
  };
}
