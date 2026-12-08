{pkgs, ...}: {
  services = {
    xserver.videoDrivers = ["nvidia"]; # still what turns on the driver
    xserver.xkb.layout = "us";
    libinput.enable = true;
    gvfs.enable = true; # Mount, trash, and other functionalities
    tumbler.enable = true; # Thumbnail support for images
  };

  xdg.portal = {
    enable = true;
    extraPortals = [pkgs.xdg-desktop-portal-gtk];
    # programs.hyprland adds xdg-desktop-portal-hyprland and its portals.conf.
    # The share picker is skipped by ~/.config/hypr/xdph.conf (always DP-3).
  };
}
