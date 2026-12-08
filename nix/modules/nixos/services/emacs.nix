{pkgs, ...}: {
  services.emacs = {
    enable = true;
    # Pure-GTK build: native Wayland, so it stays sharp at fractional scale.
    # The default (X11) build runs under XWayland and gets blurry upscaling.
    package = pkgs.emacs-pgtk;
    startWithGraphical = false;
  };
}
