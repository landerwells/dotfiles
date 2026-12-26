# Core: what every host gets, seneca included. The dotfiles linked everywhere
# (STOW in the Makefile) rely on these packages and nothing else.
# The Mac and epictetus add workstation.nix on top.
{
  lib,
  pkgs,
  ...
}: {
  nix.settings = {
    experimental-features = ["nix-command" "flakes"];
    # Profiles and channels under ~/.local/state, not ~/.nix-profile, ~/.nix-defexpr.
    use-xdg-base-directories = true;
  };

  programs = {
    zsh.enable = true;

    # Every host in keys.nix is a known host, so the first `ssh seneca` from
    # any machine needs no trust-on-first-use prompt.
    ssh.knownHosts = lib.mapAttrs (_: publicKey: {inherit publicKey;}) (import ../../keys.nix).hosts;
  };

  environment = {
    # zsh-syntax-highlighting installs to share/zsh-syntax-highlighting rather than
    # share/zsh, so link it into /run/current-system/sw explicitly.
    pathsToLink = ["/share/zsh-syntax-highlighting"];

    systemPackages = with pkgs; [
      bc # tmux.conf
      btop
      coreutils
      dig
      fd
      fzf
      git
      gnumake
      jq
      killall
      ncdu
      neovim
      openssh
      ripgrep
      rsync # make deploy
      stow
      tmux
      unzip
      zip

      # zsh plugins, sourced from /run/current-system/sw/share in .zshrc
      zsh-autopair
      zsh-autosuggestions
      zsh-syntax-highlighting
    ];
  };
}
