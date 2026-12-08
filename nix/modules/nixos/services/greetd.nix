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
      # tuigreet on the console, at boot and after logout.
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

  # swaybg (Hyprland autostart) and swaylock read the wallpaper from here.
  environment.etc."wallpaper.png".source = ../../../hosts/nixos/wallpaper.png;
}
