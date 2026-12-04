{ lib, pkgs, ... }:

let
  terminalUseInstructionText = lib.strings.trim ''
    - Use `tu` for interactive applications and headless terminal sessions. Run `tu usage` first and pass `--name` for multiple sessions.
  '';

  terminalUseCommandContext = lib.strings.trim ''
    - `tu` — drives headless terminal sessions; background daemon auto-starts on first use; `run`/`kill`/`type`/`press`/`paste`/`mouse`/`resize`/`scrollback` mutate the session, `screenshot`/`list`/`status`/`monitor`/`usage` read state
  '';
in
{
  agents.permissions.default.commands.allow = [ "tu" ];

  agents.instructionText = lib.mkAfter terminalUseInstructionText;

  agents.commandContext = lib.mkAfter terminalUseCommandContext;

  home.packages = [ pkgs.llm-agents.terminal-use ];
}
