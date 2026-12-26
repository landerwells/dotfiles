{
  inputs,
  user,
  ...
}: {
  imports = [
    ../../modules/shared/workstation.nix
    inputs.nix-homebrew.darwinModules.nix-homebrew
  ];

  nixpkgs.hostPlatform = "aarch64-darwin";

  users.users.${user}.home = "/Users/${user}";

  # ~/.zshrc runs compinit itself (with its dump in ~/.cache/zsh); the
  # /etc/zshrc one would run it twice and write ~/.zcompdump.
  programs.zsh = {
    enableCompletion = false;
    enableBashCompletion = false;
  };

  nix = {
    settings.trusted-users = ["@admin"];
    gc = {
      automatic = true;
      interval = {
        Weekday = 0;
        Hour = 2;
        Minute = 0;
      };
      options = "--delete-older-than 30d";
    };
  };

  nix-homebrew = {
    inherit user;
    enable = true;
    taps = {
      "homebrew/homebrew-core" = inputs.homebrew-core;
      "homebrew/homebrew-cask" = inputs.homebrew-cask;
      "nikitabobko/homebrew-tap" = inputs.homebrew-nikitabobko-tap;
    };
    mutableTaps = false;
    autoMigrate = true;
    trust.casks = ["nikitabobko/tap/aerospace"];
  };

  homebrew = {
    enable = true;
    casks = [
      "anki"
      "bitwarden"
      "claude"
      "discord"
      "emacs-app"
      "firefox"
      "ghostty"
      "karabiner-elements"
      "linearmouse"
      "maccy"
      "nikitabobko/tap/aerospace"
      "obsidian"
      "steam"
      "syncthing-app"
      "tailscale-app"
      "vorssaint"
    ];
    # cleanup left unset (not "uninstall"): running `brew bundle`'s install and
    # cleanup together in one invocation (which is what onActivation.cleanup
    # triggers) hits a Homebrew bug where its cask-name cache gets stale and it
    # wrongly thinks already-installed casks aren't declared, so it tries to
    # uninstall them all. Run `brew bundle cleanup --force` by hand instead if
    # you actually want to prune untracked casks.
    onActivation.extraEnv.HOMEBREW_BUNDLE_ADOPT = "1";
  };

  system = {
    checks.verifyNixPath = false;
    primaryUser = user;
    stateVersion = 5;

    keyboard = {
      enableKeyMapping = true;
      remapCapsLockToControl = true;
    };

    defaults = {
      SoftwareUpdate.AutomaticallyInstallMacOSUpdates = false;

      NSGlobalDomain = {
        AppleICUForce24HourTime = false;
        ApplePressAndHoldEnabled = false;
        AppleShowAllExtensions = true;
        NSWindowShouldDragOnGesture = true;
        "com.apple.mouse.tapBehavior" = 1;
        "com.apple.sound.beep.volume" = 0.0;
        "com.apple.sound.beep.feedback" = 0;
      };

      dock = {
        autohide = true;
        show-recents = false;
        launchanim = true;
        orientation = "bottom";
        tilesize = 32;
        mru-spaces = false;
      };

      finder._FXShowPosixPathInTitle = false;

      trackpad = {
        Clicking = true;
        TrackpadThreeFingerDrag = true;
      };
    };
  };
}
