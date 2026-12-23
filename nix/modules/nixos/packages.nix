{pkgs, ...}: {
  environment.systemPackages = with pkgs; [
    # Desktop applications
    anki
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
    mangohud

    # Desktop pieces around Hyprland
    adwaita-icon-theme
    hyprpicker
    swayidle
    wlopm # screen off/on for swayidle
    swaybg
    waybar
    mako
    rofi
    grim
    slurp
    wl-clipboard
    playerctl # media keys
    libnotify # notify-send, used by bin/screenshot
    pamixer
    xprop

    # Tools
    fontconfig
    gcc
    gnuplot
    jq
    ncdu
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
