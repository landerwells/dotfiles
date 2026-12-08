{
  pkgs,
  inputs,
}:
with pkgs; let
  shared-packages = import ../shared/packages.nix {inherit pkgs inputs;};
in
  shared-packages
  ++ [
    # Desktop applications (that can't be shared easily with MacOS)
    # anki
    adwaita-icon-theme
    blueman
    discord
    flatpak
    font-manager
    fontconfig
    gcc
    ghostty
    gnuplot
    hyprpicker
    # Desktop pieces around Hyprland
    swaylock
    swayidle
    wlopm # screen off/on for swayidle
    swaybg
    waybar
    mako
    grim
    slurp
    wl-clipboard
    playerctl # media keys
    libnotify # notify-send, used by bin/screenshot
    jq
    libvterm
    mangohud
    obs-studio
    pamixer
    pavucontrol
    perf
    rofi
    spotify
    unixtools.ifconfig
    unixtools.netstat
    valgrind
    vlc
    ncdu
    wiremix
    wireplumber
    # xeyes
    xprop
    zathura
    # zotero

    man-pages
    man-pages-posix

    alsa-lib
    libGL
    libx11
    libxcursor
    libxi
    libxkbcommon
    libxrandr
    vulkan-loader
    vulkan-tools
    wayland
    wayland-protocols
    pciutils
  ]
