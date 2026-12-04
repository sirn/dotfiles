{ lib, pkgs, ... }:

let
  tuicrInstructionText = lib.strings.trim ''
    - Use the `tuicr` skill and `tuicr review` CLI for live code reviews (do not run the interactive TUI or set a timeout on user review sessions).
  '';

  tuicrCommandContext = lib.strings.trim ''
    - `tuicr`: `review list`/`comments` are read-only; `review add` mutates; `tui`/`pr`/`diff` are interactive, for the user.
  '';
in
{
  agents.skillSets.tuicr = "${pkgs.local.skill-tuicr}/skills";

  agents.permissions.default.commands.allow = [ "tuicr" ];

  agents.instructionText = lib.mkAfter tuicrInstructionText;

  agents.commandContext = lib.mkAfter tuicrCommandContext;

  home.packages = [ pkgs.llm-agents.tuicr ];
}
