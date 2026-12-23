{
  inputs,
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

  # Installs direnv with nix-direnv and hooks it into zsh via /etc/zshrc.
  programs.direnv.enable = true;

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
