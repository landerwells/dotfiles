{pkgs, ...}: {
  environment.systemPackages = with pkgs; [
    claude-code
    pi-coding-agent
    alejandra
    (aspellWithDicts (d: [d.en])) # plain aspell can't find nix-store dicts
    bc
    bear
    btop
    clang-tools
    cmake
    coreutils
    dig
    direnv
    emscripten
    fd
    ffmpeg
    fzf
    gdb
    gh
    git
    gnumake
    hugo
    killall
    ledger
    libtool
    markdown-oxide
    mosh
    neomutt
    neovim
    nixd
    openssh
    pandoc
    pass
    python3
    ripgrep
    rustup
    skim
    sqlite
    stow
    tcpdump
    tmux
    tokei
    typst
    unrar
    unzip
    yazi
    zig
    zip
    zls

    # zsh plugins, sourced from /run/current-system/sw/share in .zshrc
    zsh-autopair
    zsh-autosuggestions
    zsh-syntax-highlighting
  ];
}
