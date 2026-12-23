{
  config,
  lib,
  user,
  ...
}: {
  # Boot straight into Hyprland: autologin on tty1, whose login shell execs it.
  services.getty.autologinUser = user;
  environment.loginShellInit = ''
    if [ -z "$WAYLAND_DISPLAY" ] && [ "$XDG_VTNR" = 1 ]; then
      exec ${lib.getExe' config.programs.hyprland.package "start-hyprland"}
    fi
  '';

  # Password check for the manual Quickshell lock (PamContext config "quickshell").
  security.pam.services.quickshell = {};
}
