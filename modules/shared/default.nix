{
  inputs,
  lib,
  pkgs,
  ...
}: {
  imports = [./packages.nix];

  nixpkgs.config.allowUnfree = true;
  nix.settings.experimental-features = ["nix-command" "flakes"];
  # Profiles and channels under ~/.local/state, not ~/.nix-profile, ~/.nix-defexpr.
  nix.settings.use-xdg-base-directories = true;

  # zsh-syntax-highlighting installs to share/zsh-syntax-highlighting rather than
  # share/zsh, so link it into /run/current-system/sw explicitly.
  environment.pathsToLink = ["/share/zsh-syntax-highlighting"];

  programs = {
    # Every host in keys.nix is a known host, so the first `ssh seneca` from
    # any machine needs no trust-on-first-use prompt.
    ssh.knownHosts = lib.mapAttrs (_: publicKey: {inherit publicKey;}) (import ../../keys.nix).hosts;

    # SSH client config on every machine, replacing ~/.ssh/config. Tailnet
    # hosts need no entry: MagicDNS resolves them and my username is the same
    # on all. Each machine logs in with its own ~/.ssh/id_ed25519.
    ssh.extraConfig = ''
      AddKeysToAgent yes

      # The OpenBSD VPS, until it is retired (VPS-PLAN.md §14).
      Host seneca-old
        HostName 185.52.176.170
        User lw
    '';

    # Installs direnv with nix-direnv and hooks it into zsh via /etc/zshrc.
    direnv.enable = true;
  };

  fonts.packages = with pkgs.nerd-fonts; [
    fantasque-sans-mono
    gohufont
    fira-code
    jetbrains-mono
    roboto-mono
    anonymice
    bigblue-terminal
    inputs.apple-fonts.packages.${pkgs.stdenv.hostPlatform.system}.sf-mono-nerd
  ];
}
