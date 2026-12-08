{
  config,
  pkgs,
  ...
}: let
  sway = config.programs.sway.package;

  # A bare sway that only runs the greeter, so it gets the same scale,
  # wallpaper and cursor as the real session.
  greeterSway = pkgs.writeText "greeter-sway-config" ''
    output DP-3 mode 3840x2160@240Hz scale 1.5
    output * bg /etc/wallpaper.png fill
    seat * xcursor_theme Adwaita 24
    exec "${config.services.displayManager.regreet.package}/bin/regreet; ${sway}/bin/swaymsg exit"
  '';
in {
  services.greetd.settings = {
    # Autologin once per boot; sway locks itself straight away (see sway config).
    initial_session = {
      command = "env LOCK_AT_START=1 sway";
      user = "landerwells";
    };
    # After logout: ReGreet inside sway.
    default_session.command = "${pkgs.dbus}/bin/dbus-run-session ${sway}/bin/sway --unsupported-gpu --config ${greeterSway}";
  };

  services.displayManager.regreet = {
    enable = true;
    theme.name = "Adwaita-dark";
    font = {
      package = pkgs.nerd-fonts.jetbrains-mono;
      name = "JetBrainsMono Nerd Font";
      size = 12;
    };
    settings = {
      background = {
        path = "/etc/wallpaper.png";
        fit = "Cover";
      };
      GTK.application_prefer_dark_theme = true;
      appearance.greeting_msg = "";
      widget.clock.format = "%a %d %b  %H:%M";
    };
    # Palette from DESKTOP-PLAN.md §5.7
    extraCss = ''
      window { background-color: transparent; }
      frame, .background > box > frame {
        background-color: alpha(#020f2a, 0.85);
        border: 2px solid #e8b04a;
        border-radius: 0;
      }
      button.suggested-action { background: #e8b04a; color: #020f2a; }
      label { color: #d8dee9; }
    '';
  };

  environment.etc."wallpaper.png".source = ../../../hosts/nixos/wallpaper.png;
}
