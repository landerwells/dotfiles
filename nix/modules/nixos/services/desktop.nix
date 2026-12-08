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
    wlr.enable = true;
    wlr.settings.screencast = {
      chooser_type = "none";
      output_name = "DP-3";
    };
    # the sway module sets xdg.portal.config.sway (wlr for screencast/screenshot)
  };
}
