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

  # Console lock: switches to a fresh VT with a plain password prompt and
  # blocks VT switching until unlocked; the Hyprland session keeps running.
  # Also locks before suspend/hibernate (lockOn.* default to true).
  services.physlock = {
    enable = true;
    allowAnyUser = true; # setuid wrapper so swayidle/keybind can run it
    muteKernelMessages = true;
  };

  # swaybg (Hyprland autostart) reads the wallpaper from here.
  environment.etc."wallpaper.png".source = ../../hosts/nixos/wallpaper.png;
}
