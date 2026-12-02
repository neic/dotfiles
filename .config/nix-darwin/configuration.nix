# https://nix-darwin.github.io/nix-darwin/manual/index.html

# Update macOS with:
# softwareupdate --list-full-installers
# softwareupdate --fetch-full-installer --full-installer-version

{ config, pkgs, lib, ... }: {
  options.my.pythonPackages = lib.mkOption {
    type = lib.types.listOf lib.types.package;
    default = [ ];
    description =
      "List of extra python packages to include in the system python environment.";
  };

  config = {
    my.pythonPackages = with pkgs.python314Packages; [
      gdal
      isort
      openai
      pyflakes
    ];

    environment.systemPackages = with pkgs; [
      # Applications
      darktable
      discord
      element-desktop
      (emacs-macport.overrideAttrs (oldAttrs: {
        env = (oldAttrs.env or { }) // {
          NIX_CFLAGS_COMPILE = (oldAttrs.env.NIX_CFLAGS_COMPILE or "")
            + " -DFD_SETSIZE=10000 -D_DARWIN_UNLIMITED_SELECT";
        };
      }))
      firefox
      gdal
      google-chrome
      inkscape
      iterm2
      josm
      karabiner-elements
      texliveFull
      wireshark

      # Crypto
      age
      age-plugin-se
      browserpass
      gnupg
      oath-toolkit
      passage
      qrencode
      sops

      # Spelling
      (aspellWithDicts (ds: [ ds.en ds.da ]))
      languagetool

      # Linters and formatters
      black
      dockfmt
      jsbeautifier
      nixfmt
      pre-commit
      unstable.ruff
      rustfmt
      shellcheck
      shfmt
      stylelint
      yamllint

      # LSP
      bash-language-server
      llvmPackages_19.clang-tools
      llvmPackages_19.clang-unwrapped
      pyright
      rust-analyzer
      terraform-lsp
      ty
      unstable.cargo
      yaml-language-server

      # System utils
      bash # Newer bash for nix-shell
      colordiff
      coreutils
      coreutils-prefixed # for emacs dired
      fd # emacs
      findutils
      fzf
      gitFull
      git-lfs
      gnugrep # emacs
      htop
      jq
      ncdu_1
      pv
      pwgen
      ripgrep
      silver-searcher
      trash-cli
      tree
      yq-go

      # Network
      curl
      kyrat
      nmap
      unstable.ntfy-sh
      openssh
      rsync
      sshfs # needs the macfuse cask
      wget

      # Archiving
      gzip
      unrar
      unzip
      zstd

      # Media
      atomicparsley
      ffmpeg
      imagemagick
      yt-dlp

      # Infrastructure CLIs
      gh
      glab
      (google-cloud-sdk.withExtraComponents
        [ google-cloud-sdk.components.gke-gcloud-auth-plugin ])
      k9s
      kubectl
      kubectx
      opentofu

      # Programming
      unstable.claude-agent-acp
      unstable.claude-code
      dive
      (pkgs.docker_29.override { clientOnly = true; })
      unstable.github-copilot-cli
      unstable.opencode
      unstable.opencode-desktop
      (python314.withPackages (_: config.my.pythonPackages))
    ];

    homebrew.enable = true;
    homebrew.onActivation.autoUpdate = true;
    homebrew.onActivation.cleanup = "zap";
    homebrew.onActivation.upgrade = true;
    homebrew.onActivation.extraFlags = [ "--force-cleanup" ];
    homebrew.taps = [ "homebrew/cask-versions" ];
    homebrew.casks = [
      "docker-desktop" # not in nixpkg
      "flux-app" # nixpkg not build for darwin
      "gpg-suite" # not in nixpkg
      "gramps" # nixpkg does not include .app
      "home-assistant"
      "little-snitch" # nixpkg not build for darwin
      "macfuse" # kernel extension; needed by sshfs
      "nextcloud" # nixpkg not build for darwin
      "qgis" # is broken in nixpkgs https://github.com/NixOS/nixpkgs/issues/514179
      "spotify" # Download often breaks in nixpkgs
      "steam" # nixpkg not build for darwin
      "vlc" # nixpkg not build for darwin
    ];
    # Use `mas purchase <id>` when this fails.
    homebrew.masApps = {
      "Tailscale" = 1475387142;
      "Windows App" = 1295203466;
      "Xcode" = 497799835;
    };

    fonts.packages = with pkgs; [
      nerd-fonts.blex-mono
      nerd-fonts.symbols-only
    ];

    launchd.user.agents = {
      org-pull = {
        command =
          "${pkgs.unstable.ntfy-sh}/bin/ntfy subscribe https://ntfy.neic.dk/org-updates '${pkgs.gitFull}/bin/git -C ~/org pull'";
        serviceConfig = {
          KeepAlive = true;
          RunAtLoad = false;
          StandardOutPath = "/tmp/org-pull.out.log";
          StandardErrorPath = "/tmp/org-pull.err.log";
        };
      };
    };

    system.defaults = {
      NSGlobalDomain = {
        # Keyboard
        InitialKeyRepeat = 10;
        KeyRepeat = 2;
        ApplePressAndHoldEnabled = false; # Accent menu
      };

      trackpad = {
        ActuationStrength =
          0; # Trackpad > Point & Click > Silent clicking = off
        FirstClickThreshold = 0; # Trackpad > Point & Click > Click = Light
        SecondClickThreshold = 0; # Trackpad > Point & Click > Click = Light
        TrackpadTwoFingerDoubleTapGesture =
          false; # Trackpad > Scroll & Zoom > Smart zoom = off
      };

      dock = {
        autohide = true;
        orientation = "left";
        tilesize = 24;
        static-only = true;
        wvous-bl-corner = 1; # Disabled
        wvous-br-corner = 1; # Disabled
        wvous-tl-corner = 1; # Disabled
        wvous-tr-corner = 1; # Disabled
        mru-spaces = false;
      };
      finder = {
        AppleShowAllExtensions = true;
        AppleShowAllFiles = true;
        FXPreferredViewStyle = "Nlsv";
        QuitMenuItem = true;
        ShowPathbar = true;
      };
      loginwindow = { GuestEnabled = false; };
      menuExtraClock = {
        ShowDate = 0;
        ShowSeconds = true;
      };
    };
    power.sleep.computer = 10; # min

    security.pam.services.sudo_local.touchIdAuth = true;

    programs.direnv = {
      enable = true;
      silent = true;
    };

    programs.zsh = {
      enable = true;
      enableCompletion = false; # compinit is called from .zshrc
      enableSyntaxHighlighting = true;
    };

    environment.variables = { SHELL = "${pkgs.zsh}/bin/zsh"; };

    nixpkgs.config.allowUnfree = true;
    # Workaround for slow dotnet compilation https://github.com/NixOS/nixpkgs/issues/584390
    nixpkgs.overlays = [
      (f: p: {
        dotnetCorePackages = p.dotnetCorePackages.overrideScope (
          f: p: {
            sdk_8_0 = p.sdk_8_0-bin;
            runtime_8_0 = p.runtime_8_0-bin;
            runtime_9_0 = p.runtime_9_0-bin;
          }
        );
      })
    ];
    system.stateVersion = 6;
    nix.extraOptions = ''
      experimental-features = nix-command flakes
      extra-platforms = x86_64-darwin aarch64-darwin
    '';

    services.yabai = {
      enable = true;
      config = {
        window_border = "off";
        layout = "bsp";
      };

      extraConfig = ''
        yabai -m rule --add app='System Settings' manage=off
        yabai -m rule --add title='.*Gramps' manage=off
        yabai -m rule --add app=josm manage=off
      '';
    };
  };
}
