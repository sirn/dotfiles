{
  config,
  lib,
  pkgs,
  ...
}:

let
  agentsCfg = config.agents;

  wrappedPi = config.agents.sandbox.mkWrapper {
    name = "pi";
    package = pkgs.llm-agents.pi;
    preExports = ''
      export PI_SKIP_VERSION_CHECK=1
    '';
  };
in

{
  imports = [
    ./keybindings.nix
    ./extensions/hm-shell-policy.nix
    ./extensions/hm-notify-turn-complete.nix
    ./extensions/hm-remote-models.nix
    ./extensions/hm-simple-footer.nix
    ./extensions/hm-smart-compact.nix
    ./extensions/pi-vcc.nix
  ];

  programs.pi-coding-agent = {
    enable = true;

    package = wrappedPi;

    settings = {
      defaultProvider = lib.mkDefault "google";
      defaultModel = lib.mkDefault "gemini-3.8-flash";
      defaultThinkingLevel = lib.mkDefault "high";
      extensions = lib.mkDefault [ ];
      quietStartup = true;
      hideThinkingBlock = false;
      retry = {
        maxRetries = 10;
        maxDelayMs = 0;
      };
    };

    context =
      agentsCfg.instructionText
      + "\n\n"
      + lib.strings.trim ''
        ## Harness Constraints

        - `~/.pi` is managed by Nix. Do not edit files under `~/.pi` directly because rebuilds overwrite manual changes and cause configuration drift. Edit the Nix source instead.
      '';
  };

  programs.git.ignores = lib.mkIf config.programs.pi-coding-agent.enable [ ".pi/" ];

  home.file.".pi/agent/skills".source = config.agents.skillTrees;
}
