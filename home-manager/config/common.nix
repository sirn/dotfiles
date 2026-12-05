{ ... }:

{
  imports = [
    ./agents
    ./home/colors
    ./home/email.nix
    ./home/shell.nix
    ./home/sops.nix
    ./home/xdg.nix

    # programs
    ./programs/aria2.nix
    ./programs/ast-grep.nix
    ./programs/attic.nix
    ./programs/atuin.nix
    ./programs/bash.nix
    ./programs/bat.nix
    ./programs/coreutils.nix
    ./programs/curl.nix
    ./programs/direnv.nix
    ./programs/emacs.nix
    ./programs/emacsc.nix
    ./programs/fd.nix
    ./programs/forgejo-cli.nix
    ./programs/fzy.nix
    ./programs/gh.nix
    ./programs/ghostty-terminfo.nix
    ./programs/git.nix
    ./programs/glab.nix
    ./programs/gpg.nix
    ./programs/htop.nix
    ./programs/jaq.nix
    ./programs/jjui.nix
    ./programs/jujutsu.nix
    ./programs/less.nix
    ./programs/lstr.nix
    ./programs/nix-index.nix
    ./programs/nix-output-monitor.nix
    ./programs/qalculate.nix
    ./programs/repoman.nix
    ./programs/rex.nix
    ./programs/ripgrep.nix
    ./programs/rsync.nix
    ./programs/sl.nix
    ./programs/ssh.nix
    ./programs/starship.nix
    ./programs/tincan.nix
    ./programs/tree.nix
    ./programs/wezterm-terminfo.nix
    ./programs/zmx.nix
    ./programs/zrex.nix
    ./programs/zsh.nix

    # services
    ./services/emacs.nix
    ./services/gpg-agent.nix
    ./services/podman.nix
  ];
}
