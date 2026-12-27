# The machines I sit at (Mac, epictetus): toolchains, media tools and fonts.
{
  inputs,
  pkgs,
  ...
}: {
  imports = [./default.nix];

  nixpkgs.config.allowUnfree = true;

  programs = {
    # SSH client config, replacing ~/.ssh/config. Tailnet hosts need no entry:
    # MagicDNS resolves them and my username is the same on all. Each machine
    # logs in with its own ~/.ssh/id_ed25519.
    ssh.extraConfig = ''
      AddKeysToAgent yes

      # The OpenBSD VPS, until it is retired (~/research/vps.md).
      Host seneca-old
        HostName 185.52.176.170
        User lw
    '';

    # Installs direnv with nix-direnv and hooks it into zsh via /etc/zshrc.
    direnv.enable = true;
  };

  environment.systemPackages = with pkgs; [
    claude-code
    pi-coding-agent
    alejandra
    (aspellWithDicts (d: [d.en])) # plain aspell can't find nix-store dicts
    bear
    clang-tools
    cmake
    emscripten
    ffmpeg
    gdb
    gh
    hugo
    libtool
    nixd
    pandoc
    pass
    python3
    rustup
    skim
    sqlite
    tcpdump
    tokei
    typst
    unrar
    yazi
    zig
    zls
  ];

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
