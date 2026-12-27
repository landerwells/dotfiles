{pkgs, ...}: {
  environment.systemPackages = with pkgs; [
    # Desktop applications
    # anki # Off until nixpkgs fixes its build (orjson now needs meteorjson)
    calibre
    discord
    ghostty
    obsidian
    spotify
    vlc
    zathura
    font-manager
    pavucontrol
    wiremix
    bluetui # bar bluetooth icon
    mangohud

    # Desktop pieces around Hyprland
    adwaita-icon-theme
    hyprpicker
    quickshell # bar, notifications, launcher, lock, wallpaper
    grim
    slurp
    satty # annotate, from the bin/screenshot notification
    tesseract # bin/screenshot text
    wl-clipboard
    playerctl # media keys
    libnotify # notify-send, used by bin/screenshot
    pamixer
    xprop

    # Tools
    fontconfig
    gcc
    gnuplot
    pciutils
    perf
    unixtools.ifconfig
    unixtools.netstat
    valgrind
    vulkan-tools
    man-pages
    man-pages-posix
  ];
}
