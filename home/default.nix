{ inputs, pkgs, lib, config, osConfig, ... }:

with lib;

let
  mylib = import ../lib { inherit inputs lib pkgs; };
in
with mylib;
{
  imports = mylib.mapModulesRec' (toString ./modules) import;

  options.graphical = mkBoolOpt true;

  config = {
    home.stateVersion = "23.11";

    fonts = {
      fontconfig.enable = true;
    };

    home.packages = (with pkgs; [
      # TODO: move fonts to own module
      nerd-fonts.fira-code
      nerd-fonts.hack
      nerd-fonts.symbols-only # "Symbols Nerd Font Mono", used by nerd-icons in Emacs
      et-book
      dejavu_fonts

      # Need later version of bash for nix-shell to work correctly on macos
      bash

      # GNU Parallel my beloved
      parallel

      # Download stuff boi
      wget

      # graphs in the terminal
      youplot

      # graphs in svg
      graphviz

      # C stuff
      gnumake
      gcc
      cmake
      glibtool

      # Task runner
      just

      # Terminal Markdown viewer/browser
      frogmouth

      # bat is a better cat (as a program, at least)
      bat

      # Dust is a better version of du
      dust

      # Eza is a better version of ls
      eza

      # fd is a better version of find
      fd

      # mob.sh - git-powered pair/mob programming tool
      mob

      # htop and btop are system dashboards for the terminal
      htop

      # Pandoc is a document converter
      pandoc

      # PHP & composer
      # php82
      # php82Packages.composer

      # Expo development utils
      watchman
      zulu # OpenJDK distro

      # Latex stuff TODO: move to a module
      # texlive.combined.scheme-full
      # GNU roff - typesetting, pdf converting stuff
      groff

      # Haskell
      cabal-install
      ghc

      # Image to Ascii
      ascii-image-converter

      # Text to 3D Ascii Text
      figlet

      # Git Repo information
      onefetch

      # CLI Calendar
      khal
      khard
      vdirsyncer

      # better man page replacements
      tldr
      cheat

      # Note taking (org-roam compatible)
      logseq

      _1password-cli

      # AI stuff
      claude-code
      codex
      copilot-language-server

      # AST-aware code search
      ast-grep

      # Connect to private nix cache
      attic-client

      # AI Harness
      unstable.pi-coding-agent
    ]) ++ lib.optionals (pkgs.stdenv.isLinux && config.graphical) [
      # Claude Desktop GUI. Linux-only and graphical-gated. Repackaged in-repo
      # from Anthropic's official .deb; see packages/claude-desktop.
      pkgs.my.claude-desktop
    ];

    # Let Home Manager install and manage itself.
    programs.home-manager.enable = true;

    programs.nh.enable = true;

    # Regardlass of whether I'm using Bash (I'm not),
    # I need an up-to-date binary for nix-shell and some other settings in ".profile" that
    # are only there when `bash` is enabled.
    # programs.bash.enable = true;

    programs.man.enable = true;

    services.syncthing.enable = true;
    # services.syncthing.tray = true;


    modules.shell.atuin.enable = true;

    modules.scripts.enable = true;

    modules.shell.zsh.enable = true;
    modules.shell.zsh.aliases.ungron = "gron --ungron";

    modules.shell.zoxide.enable = true;

    modules.shell.tmux.enable = true;
    modules.shell.gnupg = {
      enable = true;
      public_key = "03746612698994281D322B09923BC5E9B4E9509B";
      keygrip = "1050A7CD50EAFCD36E696470775BC39D6FFA47A4";
    };

    modules.shell.git.enable = true;
    modules.shell.direnv.enable = true;
    modules.shell.devenv.enable = true;
    modules.shell.devenv.useHook = false;
    modules.shell.mise.enable = true;
    modules.shell.zk.enable = true;

    modules.editors.neovim.enable = true;
    modules.editors.emacs.enable = true;
    modules.editors.zed.enable = true;

    modules.dev.rust.enable = true;
    modules.dev.web.enable = true;
    modules.dev.jsonnet.enable = true;
    modules.dev.dhall.enable = false;
    modules.dev.cloud.enable = true; modules.dev.nix.enable = true;
    modules.dev.gleam.enable = true;
    modules.dev.lua.enable = true;
    modules.dev.python.enable = true;
    modules.dev.lean.enable = true;
    modules.dev.pie.enable = true;
    modules.dev.sage.enable = false;

    modules.dev.docker.enable = true;
    modules.dev.colima.enable = pkgs.stdenv.isDarwin; # I only need a docker runtime on MacOs

    # Bit of a catch-all for LSP stuff until I find a better spot
    # without having to create a new module for every one
    modules.editors.lsp.enable = true;

    # TODO: Create idiomatic NixOS module for Neovim
    home.sessionVariables.EDITOR = "nvim";


    modules.tools.vagrant.enable = false;
    modules.tools.podman.enable = true;

    # modules.syncthing.enable = true;

    modules.bitwarden.enable = false;
    modules.password-store.enable = true;
    modules.password-store.extra-gpg-ids = [ "F3845C9C037695E21465F32783E35D34467220C7" ];

    modules.tools.container.enable = true;
    modules.tools.aws.enable = true;
    modules.tools.graphify.enable = true;

    modules.terminal.kitty.enable = true;

    modules.shell.manix.enable = true;

    modules.gui.plasma.enable = config.graphical;
    modules.gui.hyprland.enable = config.graphical;

    modules.gui.kmail.enable = config.graphical && pkgs.stdenv.isLinux;

    modules.mail.enable = true;

    # modules.firefox.enable = !pkgs.stdenv.isDarwin; # Firefox packdge doesn't work on Darwin :(

    modules.firefox.enable = true;

    modules.tools.pi.enable = true;

    modules.shell.jujutsu.enable = true;

    modules.shell.pay-respects.enable = true;

    modules.shell.zsh.envInit = ''
      # Use clang++ instead of g++
      export CXX=clang++
      # Prioritize nix binaries of system ones
      export PATH=$HOME/.nix-profile/bin:$PATH
    '';

    nix = 
    let
      systemNixPkg = if osConfig != null then osConfig.nix.package else pkgs.nix;
    in
    {
      package = mkDefault systemNixPkg;
      registry.nixpkgs.flake = inputs.nixpkgs;
      settings = {
        build-users-group = "nixbld";
        experimental-features = [ "nix-command flakes" ];
        cores = 0;
        max-jobs = 16;
        trusted-users = [ "root" "tibor" "tibor.pilz" "tiborpilz" ];
        # The attic cache on klaus is a plain binary cache for pulls — no attic
        # client needed here. Uncomment once the cache exists; grab the key with
        #   curl -s https://cache.tiborpilz.xyz/_api/v1/cache-config/nixos | jq -r .public_key
        # (works unauthenticated after `attic cache configure nixos --public`).
        trusted-substituters = [ "https://cache.nixos.org/" "https://tiborpilz.cachix.org/" ];
        substituters = [
          "https://cache.nixos.org/"
          "https://nix-community.cachix.org/"
          "https://tiborpilz.cachix.org/"
          "https://codex-cli.cachix.org/"
          # "https://cache.tiborpilz.xyz/nixos"
        ];
        trusted-public-keys = [
          "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
          "tiborpilz.cachix.org-1:KyBjAXY8eblxntQ+OG13IjT+M222VxT+25yw1lqnQS4="
          "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
          "codex-cli.cachix.org-1:1Br3H1hHoRYG22n//cGKJOk3cQXgYobUel6O8DgSing="
          # "nixos:<public key from the curl above>"
        ];
        system-features = [ "big-parallel" "kvm" "recursive-nix" ];
      };
    };
  };
}
