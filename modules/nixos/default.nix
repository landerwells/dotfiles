{
  inputs,
  pkgs,
  ...
}: {
  imports = [
    inputs.agenix.nixosModules.default
    inputs.rex.nixosModules.default
    ./calibre-web.nix # Book library (tailnet)
    ./greetd.nix # tuigreet login, console lock
    ./maintenance.nix # Nightly upgrade, weekly GC
    ./packages.nix
    ./seneca-backup.nix # Hourly pull of the git repos on seneca
    ./syncthing.nix # File sync
    ./tailscale.nix # VPN, tailnet-only services
  ];

  services = {
    # Desktop
    xserver.videoDrivers = ["nvidia"]; # still what turns on the driver
    libinput.enable = true;
    gvfs.enable = true; # Mount, trash, and other functionalities
    tumbler.enable = true; # Thumbnail support for images
    blueman.enable = true;
    flatpak.enable = true;

    pipewire = {
      enable = true;
      alsa.enable = true;
      alsa.support32Bit = true;
      pulse.enable = true;
    };

    printing = {
      enable = true;
      drivers = [pkgs.brlaser]; # Brother printer driver
    };

    emacs = {
      enable = true;
      # Pure-GTK build: native Wayland, so it stays sharp at fractional scale.
      package = pkgs.emacs-pgtk;
      startWithGraphical = false;
    };

    # Reachable over the tailnet only (tailscale0 is trusted, see tailscale.nix).
    openssh = {
      enable = true;
      openFirewall = false;
      allowSFTP = false;
      settings = {
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
        PermitRootLogin = "no";
      };
    };

    # Served on the tailnet by tailscale.nix; Postgres is pinned because its
    # data directory is tied to the major version.
    immich = {
      enable = true;
      host = "127.0.0.1";
    };
    postgresql.package = pkgs.postgresql_16;
  };

  security.rtkit.enable = true;

  xdg.portal = {
    enable = true;
    extraPortals = [pkgs.xdg-desktop-portal-gtk];
    # programs.hyprland adds xdg-desktop-portal-hyprland and its portals.conf.
    # The share picker is skipped by ~/.config/hypr/xdph.conf (always DP-3).
  };
}
