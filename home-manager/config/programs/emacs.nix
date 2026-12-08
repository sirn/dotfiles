{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.emacs;

  notmuchcfg = config.programs.notmuch;

  swaycfg = config.wayland.windowManager.sway;

  niricfg = config.wayland.windowManager.niri;

  # Emacs font size: use 1.33x on Linux for better readability (16 vs 12)
  emacsFontSize =
    if pkgs.stdenv.hostPlatform.isDarwin then
      config.home.fonts.editor.size
    else
      builtins.floor (config.home.fonts.editor.size * 1.33 + 0.5);

  # Wrap tenv to auto-install appropriate terraform version
  tenvWrapped = pkgs.tenv.overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.makeWrapper ];

    postInstall = (old.postInstall or "") + ''
      for program in "$out"/bin/*; do
        if [ -f "$program" ]; then
          wrapProgram "$program" --set TENV_AUTO_INSTALL true
        fi
      done
    '';
  });

  hasGui = swaycfg.enable || niricfg.enable;

  baseEmacs =
    if (pkgs.stdenv.hostPlatform.isLinux && hasGui) then
      pkgs.emacs-pgtk
    else if pkgs.stdenv.hostPlatform.isDarwin then
      pkgs.emacs
    else
      pkgs.emacs-nox;

  emacsBinDeps = pkgs.stdenv.mkDerivation {
    name = "emacs-bin-deps";
    nativeBuildInputs = with pkgs; [
      makeWrapper
      fd
      jq
      nixfmt
      nodejs
      pandoc
      ripgrep
      shellcheck
      shfmt
      hunspell.bin
      buf

      # LSPs
      clang-tools
      clojure-lsp
      gopls
      intelephense
      nixd
      pyright
      rubyPackages.ruby-lsp
      bash-language-server
      dockerfile-language-server
      svelte-language-server
      vscode-langservers-extracted
      typescript-language-server
      yaml-language-server
      protols

      tenvWrapped

      # terraform-ls looks up `terraform` binary via $PATH but bin deps
      # is injected via exec-path only, so we need to inject bin deps path
      # explicitly here
      (terraform-ls.overrideAttrs (old: {
        nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ makeWrapper ];
        postInstall = (old.postInstall or "") + ''
          wrapProgram $out/bin/terraform-ls \
            --prefix PATH : ${tenvWrapped}/bin
        '';
      }))
    ];

    phases = [ "installPhase" ];

    installPhase = ''
      mkdir -p "$out"

      for pkg in $nativeBuildInputs; do
        if [ -d "$pkg"/bin ]; then
          for bin in "$pkg/bin/"*; do
            if [ -x "$bin" ]; then
              ln -s "$bin" "$out"/"$(basename "$bin")"
            fi
          done
        fi
      done
    '';
  };

  earlyInitEl = pkgs.writeText "early-init.el" (
    ''
      ;; -*- lexical-binding: t; no-native-compile: t -*-
      (setq inhibit-startup-screen t)
      (defvar gemacs-nix-config-directory user-emacs-directory)

      ;; Font configuration (from home.fonts module)
      ;; Emacs uses 1.33x the editor font size on Linux for better readability
      (defvar gemacs-font "${config.home.fonts.editor.monospace}")
      (defvar gemacs-font-size ${toString emacsFontSize})

      ;; Redirect writable state to ~/.emacs.d/ since user-emacs-directory
      ;; points to the read-only Nix store
      (defvar no-littering-etc-directory (expand-file-name "etc/" "~/.emacs.d/"))
      (defvar no-littering-var-directory (expand-file-name "var/" "~/.emacs.d/"))
    ''
    + lib.optionalString (cfg.afterInitExtra != "") ''

      ;; Load after-init extras via gemacs-after-init-hook
      (add-hook 'gemacs-after-init-hook
        (lambda () (load (expand-file-name "after-init-extra.el" gemacs-nix-config-directory))))
    ''
  );

  afterInitExtraEl = pkgs.writeText "after-init-extra.el" (
    ''
      ;; -*- lexical-binding: t; no-native-compile: t -*-

    ''
    + cfg.afterInitExtra
  );

  emacsConfigDir = pkgs.runCommand "emacs-config" { } (
    ''
      mkdir -p $out/{packages,var}

      cp ${earlyInitEl} $out/early-init.el
      cp ${../../../etc/emacs/init.el} $out/init.el
    ''
    + lib.optionalString (cfg.afterInitExtra != "") ''
      cp ${afterInitExtraEl} $out/after-init-extra.el
    ''
    + ''

      for f in ${../../../etc/emacs/packages}/*.el; do
        cp "$f" $out/packages/
      done

      ln -s ${pkgs.parinfer-rust-emacs} $out/var/parinfer-rust
      ln -s ${(pkgs.emacsPackagesFor baseEmacs).treesit-grammars.with-all-grammars} $out/var/treesit-grammars
      ln -s ${pkgs.scowl} $out/var/scowl
      ln -s ${emacsBinDeps} $out/var/emacs-bin-deps

      cp -r ${../../../etc/emacs/templates} $out/var/templates
    ''
  );

  wrappedEmacs = pkgs.symlinkJoin {
    name = "emacs-wrapped";
    paths = [ baseEmacs ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/emacs \
        --add-flags "--init-directory=${emacsConfigDir}"

      # On macOS, wrapProgram above only touches bin/emacs. Emacs.app keeps
      # the raw launcher, which skips --init-directory, so double-clicking it
      # loads no user config. emacsWithPackages later wraps this same binary
      # with a package-load shell (.Emacs-wrapped) that execs through here, so
      # pointing it at the already-wrapped bin/emacs propagates the flag.
      ${lib.optionalString pkgs.stdenv.hostPlatform.isDarwin ''
        appEmacs="$out/Applications/Emacs.app/Contents/MacOS/Emacs"
        rm "$appEmacs"
        makeWrapper "$out/bin/emacs" "$appEmacs"
      ''}
    '';
    inherit (baseEmacs) meta;
    passthru =
      (baseEmacs.passthru or { })
      // {
        inherit (baseEmacs) src;
      }
      // lib.optionalAttrs (baseEmacs ? LIBRARY_PATH) { inherit (baseEmacs) LIBRARY_PATH; };
  };
in
{
  programs.emacs = {
    enable = true;

    package = lib.mkDefault wrappedEmacs;

    extraPackages =
      epkgs:
      with epkgs;
      [
        # Early packages
        el-patch
        general
        no-littering
        s
        sqlite3
        use-package

        # AI packages
        pkgs.local.emacsPackages.phscroll

        # org packages
        org
        org-modern
        org-ql
        org-super-agenda

        # Packages
        ace-link
        ace-window
        auto-dark
        avy
        clipetty
        consult
        corfu
        corfu-prescient
        doom-modeline
        dtrt-indent
        eat
        editorconfig
        eldoc
        embark
        embark-consult
        envrc
        evil
        evil-collection
        evil-commentary
        evil-matchit
        evil-mc
        evil-org
        evil-surround
        flymake-collection
        forge
        ghub
        diff-hl
        helpful
        magit
        marginalia
        nerd-icons
        nerd-icons-dired
        nix-ts-mode
        ob-restclient
        orderless
        outline-indent
        parinfer-rust-mode
        pinentry
        prescient
        project
        psc-ide
        rainbow-delimiters
        rainbow-mode
        restclient
        smartparens
        sql-indent
        tempel
        treemacs
        treemacs-evil
        treemacs-nerd-icons
        treesit-grammars.with-all-grammars
        vundo
        unkillable-scratch
        vertico
        vertico-prescient
        visual-regexp
        vterm
        which-key

        (apheleia.overrideAttrs (old: {
          nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ pkgs.makeWrapper ];

          postInstall = (old.postInstall or "") + ''
            wrapProgram $out/share/emacs/site-lisp/elpa/${old.pname}-${old.version}/scripts/formatters/apheleia-npx \
              --prefix PATH : ${lib.makeBinPath [ pkgs.prettier ]}
            wrapProgram $out/share/emacs/site-lisp/elpa/${old.pname}-${old.version}/scripts/formatters/apheleia-phpcs \
              --prefix PATH : ${lib.makeBinPath [ pkgs.php83Packages.php-codesniffer ]}
          '';
        }))

        (visual-regexp-steroids.overrideAttrs (old: {
          postPatch = (old.postPatch or "") + ''
            substituteInPlace visual-regexp-steroids.el \
              --replace "python %s" "${pkgs.python3}/bin/python3 %s"
          '';
        }))

        # Languages
        ansible
        ansible-doc
        clojure-mode
        clojure-ts-mode
        dockerfile-mode
        elixir-mode
        erlang
        go-mode
        groovy-mode
        haskell-mode
        hcl-mode
        jq-mode
        json-mode
        jsonnet-mode
        lua-mode
        markdown-mode
        nim-mode
        nix-mode
        pandoc-mode
        php-mode
        protobuf-mode
        purescript-mode
        rust-mode
        svelte-mode
        terraform-mode
        toml-mode
        typescript-mode
        web-mode
        with-editor
        yaml-mode
        zencoding-mode
      ]
      ++ (
        if notmuchcfg.enable then
          [
            # notmuch package also contains notmuch-mode so it needs to be here
            # instead of in emacs-bin-deps below
            notmuch
          ]
        else
          [ ]
      )
      ++ (
        if pkgs.stdenv.hostPlatform.isDarwin then
          [
            exec-path-from-shell
            osx-trash
            pbcopy
          ]
        else
          [ ]
      )
      ++ (cfg.themePackages epkgs);
  };
}
