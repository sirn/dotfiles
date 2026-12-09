{
  config,
  lib,
  pkgs,
  ...
}:

let
  tomlFormat = pkgs.formats.toml { };

  repomanSkillSet = pkgs.writeTextDir "repoman/SKILL.md" ''
    ---
    name: repoman
    type: reference
    description: Reference for using repoman to locate, clone, sync, and manage local repository/workspace directories. Read when navigating or creating repos/workspaces under ~/Dev.
    ---

    ## Overview

    Repoman organizes repositories under host/repo directory layouts and tracks named workspaces.

    Configured roots:

    - `${config.home.homeDirectory}/Dev/src`
    - `${config.home.homeDirectory}/Dev/go/gopath/src`

    Configured workspace roots:

    - `${config.home.homeDirectory}/Dev/workspace`
    - `${config.home.homeDirectory}/Dev/adhoc`

    ## Common Commands

    - `repoman sync` - refresh known repositories/workspaces.
    - `repoman list` - list known repository directories.
    - `repoman clone <url>` - clone into the configured host/repo layout.
    - `repoman clone --backend jj <url>` - clone using Jujutsu.
    - `repoman clone --backend git <url>` - clone using Git.
    - `repoman pull-all` - update repositories on allowed branches.
    - `repoman workspace add <name> <repo-path>` - create or extend a named workspace.
    - `repoman workspace list` - list workspace directories.
    - `repoman workspace list --repo` - list repositories inside workspaces.
    - `repoman workspace delete <name>` - delete a workspace after confirmation.

    ## Directory Layout

    - Source repos: `${config.home.homeDirectory}/Dev/src/<host>/<owner>/<repo>`
    - Workspaces: `${config.home.homeDirectory}/Dev/workspace/<name>/<repo>`
    - Ad-hoc projects: `${config.home.homeDirectory}/Dev/adhoc/<name>`

    ## Safety

    - Treat workspace deletion as destructive because it removes workspace files and links that can be hard to recover. Ask before running `repoman workspace delete` unless the user explicitly requested it.
    - Do not run `repoman pull-all` unless the user asks for a batch update, because it pulls across unrelated repositories and can introduce changes outside the current task.
    - Stay inside the current project or workspace (for `${config.home.homeDirectory}/Dev/workspace/<name>/...`, treat `${config.home.homeDirectory}/Dev/workspace/<name>` as the boundary) unless the user explicitly asks otherwise, so edits and searches do not affect unrelated projects.
    - When you only need to locate a repository or workspace, prefer read-only commands (`repoman list`, `repoman find <name>`, and `repoman workspace list`) so you do not trigger network calls or modify local state.
  '';

  repomanInstructionText = lib.strings.trim ''
    - Use `repoman` (`repoman list`, `repoman workspace list`) to locate repositories and workspaces, and read the `repoman` skill before cloning, syncing, or modifying workspaces.
  '';
  fzyCmd = lib.getExe pkgs.fzy;
in
{
  home.packages = with pkgs; [ local.repoman ];

  agents.skillSets.repoman = repomanSkillSet;
  agents.instructionText = lib.mkAfter repomanInstructionText;
  agents.permissions.default.commands.allow = [
    "repoman list"
    "repoman workspace list"
  ];

  xdg.configFile."repoman/config.toml".source = tomlFormat.generate "repoman-config" {
    roots = [
      "${config.home.homeDirectory}/Dev/src"
      "${config.home.homeDirectory}/Dev/go/gopath/src"
    ];
    workspaces = [
      "${config.home.homeDirectory}/Dev/workspace"
      "${config.home.homeDirectory}/Dev/adhoc"
    ];
  };

  # Allow repoman to clone and manage repos/workspaces from inside the agent sandbox.
  agents.sandbox.extraWritePaths = [
    "${config.home.homeDirectory}/Dev/src"
    "${config.home.homeDirectory}/Dev/go/gopath/src"
    "${config.home.homeDirectory}/Dev/workspace"
    "${config.home.homeDirectory}/Dev/adhoc"
  ];

  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable ''
    # Quickly jump into dev project directory.
    ggd() {
      local dir

      dir=$(repoman list | "${fzyCmd}" -q "$*")
      if [ -z "$dir" ]; then
          return
      fi

      builtin cd "$dir" || return 1
    }

    # Quickly jump into workspace directory.
    ggw() {
      local dir

      dir=$(repoman workspace list | "${fzyCmd}" -q "$*")
      if [ -z "$dir" ]; then
          return
      fi

      builtin cd "$dir" || return 1
    }
  '';

  programs.fish.functions = lib.mkIf config.programs.fish.enable {
    ggd = {
      body = ''
        set -l dir (repoman list | ${fzyCmd} -q "$argv")
        if test -z "$dir"
          return
        end
        cd $dir
      '';
    };

    ggw = {
      body = ''
        set -l dir (repoman workspace list | ${fzyCmd} -q "$argv")
        if test -z "$dir"
          return
        end
        cd $dir
      '';
    };
  };
}
