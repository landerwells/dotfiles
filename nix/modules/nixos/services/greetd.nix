{
  config,
  lib,
  pkgs,
  ...
}: let
  sessions = "${config.services.displayManager.sessionData.desktops}/share/wayland-sessions";
in {
  services.greetd = {
    enable = true;
    useTextGreeter = true; # keeps boot messages off the greeter's tty

    settings = {
      # Autologin once per boot; sway locks itself straight away (see sway config).
      initial_session = {
        command = "env LOCK_AT_START=1 sway";
        user = "landerwells";
      };

      # After logout: tuigreet on the console.
      default_session = {
        user = "greeter";
        command = lib.concatStringsSep " " [
          (lib.getExe pkgs.tuigreet)
          "--time --time-format '%a %d %b  %-I:%M %p'"
          "--remember --remember-session"
          "--asterisks"
          "--sessions ${sessions}"
          "--theme 'border=darkgray;title=gray;greet=gray;prompt=gray;input=white;time=gray;action=darkgray;button=gray'"
        ];
      };
    };
  };

  # Sway and swaylock read the wallpaper from here.
  environment.etc."wallpaper.png".source = ../../../hosts/nixos/wallpaper.png;
}
