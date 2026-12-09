{
  config,
  lib,
  pkgs,
  ...
}:

let
  agentsCfg = config.agents;

  # lofi's dirs::config_dir() resolves to ~/Library/Application Support on
  # macOS, not ~/.config, so point it at the home-manager-managed config file.
  wrappedLofi = config.agents.sandbox.mkWrapper {
    name = "lofi";
    package = pkgs.local.lofi;
  };

  toCommandEntry =
    entry:
    if builtins.isString entry then
      {
        match = entry;
        mode = "prefix";
      }
    else
      {
        match = entry.match;
        mode = entry.mode;
      };

  toWrapperKind = kind: lib.replaceStrings [ "-" ] [ "_" ] kind;

  policyFromPermissions = {
    allow = map toCommandEntry agentsCfg.permissions.default.commands.allow;
    ask = map toCommandEntry agentsCfg.permissions.default.commands.ask;
    deny = map toCommandEntry agentsCfg.permissions.default.commands.deny;
    wrappers = map (w: {
      name = w.name;
      kind = toWrapperKind w.kind;
    }) agentsCfg.permissions.default.wrappers;
    redirects = {
      action = agentsCfg.permissions.default.redirects.action or "ask";
    };
    heredocs = {
      action = agentsCfg.permissions.default.heredocs.action or "ask";
    };
  };
in
{
  programs.lofi = {
    enable = true;

    package = wrappedLofi;

    instructionText =
      agentsCfg.instructionText
      + "\n\n"
      + lib.strings.trim ''
        ## Code Mode

        - Batch work into as few `exec` calls as possible by combining multiple `lofi.*` calls (`read`, `grep`, `find`, `ls`, `edit`, `write`, `patch`, `bash`) in one script to cut tool-call round trips and latency.
        - Filter and transform results in JavaScript before returning so raw data does not bloat the context. Start a new `exec` call only when the next step depends on returned output.
        - Pass unrelated shell commands as separate `lofi.bash` calls in the same `exec` script instead of chaining them in one shell string so each command matches policy rules cleanly.
      '';

    policy.rules = policyFromPermissions;

    settings = {
      bash.pass_env = agentsCfg.requiredEnvs;
    };
  };

  home.file.".config/lofi/skills".source = config.agents.skillTrees;
}
