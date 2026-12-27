{
  inputs,
  pkgs,
  ...
}: {
  imports = [
    inputs.agenix.nixosModules.default
    inputs.rex.nixosModules.default
    ./calibre-web.nix # Book library (tailnet)
    ./login.nix # Autologin into Hyprland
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

    # RSS reader, served on the tailnet by tailscale.nix. Its users came with
    # the database from the old VPS, so no admin account to create.
    miniflux = {
      enable = true;
      config = {
        LISTEN_ADDR = "127.0.0.1:8081";
        BASE_URL = "https://epictetus.tailcf03d5.ts.net:8081";
        CREATE_ADMIN = false;
      };
    };
  };

  security.rtkit.enable = true;

  xdg.portal = {
    enable = true;
    extraPortals = [pkgs.xdg-desktop-portal-gtk];
    # programs.hyprland adds xdg-desktop-portal-hyprland and its portals.conf.
    # The share picker is skipped by ~/.config/hypr/xdph.conf (always DP-3).
  };
}
