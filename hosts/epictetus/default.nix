{
  config,
  lib,
  pkgs,
  user,
  ...
}: {
  imports = [
    ./hardware.nix
    ../../modules/shared
    ../../modules/nixos
  ];

  boot.loader = {
    systemd-boot = {
      enable = true;
      configurationLimit = 42;
    };
    efi.canTouchEfiVariables = true;
  };

  networking = {
    hostName = "epictetus";
    networkmanager.enable = true;
  };
  time.timeZone = "America/Chicago";
  i18n.defaultLocale = "en_US.UTF-8";
  documentation.man.cache.enable = true;

  nix.settings.trusted-users = ["@wheel"];

  # CS2 was forcing the machine into disk swap. Prefer fast compressed RAM swap
  # and keep the disk swap only as a low-priority fallback; skip expensive
  # swap-in clustering under memory pressure.
  zramSwap = {
    enable = true;
    algorithm = "zstd";
    memoryPercent = 100;
    priority = 100;
  };
  boot.kernel.sysctl."vm.page-cluster" = 0;

  # intel_pstate only exposes "powersave" and "performance" on this CPU.
  # CS2 was running with every core on powersave, unlike typical Windows gaming mode.
  powerManagement.cpuFreqGovernor = "performance";

  programs = {
    gnupg.agent.enable = true;
    zsh.enable = true;

    # Hyprland scales the 4K monitor by 1.5; render Firefox a bit smaller than that.
    # "default" (not locked) so it can still be tweaked in about:config.
    firefox = {
      enable = true;
      preferencesStatus = "default";
      preferences."layout.css.devPixelsPerPx" = "1.25";
    };

    hyprland = {
      enable = true;
      xwayland.enable = true;
    };

    # NVENC screen recording for bin/screenrecord; the module adds the
    # setcap wrapper it needs to capture without a portal prompt.
    gpu-screen-recorder.enable = true;

    # GTK and cursor theme, set once for every toolkit
    dconf.enable = true;
    dconf.profiles.user.databases = [
      {
        settings."org/gnome/desktop/interface" = {
          color-scheme = "prefer-dark";
          gtk-theme = "Adwaita-dark";
          icon-theme = "Adwaita";
          cursor-theme = "Adwaita";
          cursor-size = lib.gvariant.mkInt32 24;
        };
      }
    ];

    steam = {
      enable = true;
      extraCompatPackages = [pkgs.proton-ge-bin];
    };
    gamemode = {
      enable = true;
      settings.general = {
        renice = 10;
        softrealtime = "auto";
      };
    };
  };

  environment.sessionVariables = {
    NIXOS_OZONE_WL = "1"; # Hint electron apps to use wayland
    PATH = ["$HOME/dotfiles/bin" "$HOME/.config/emacs/bin"];
    LIBVA_DRIVER_NAME = "nvidia";
    XDG_SESSION_TYPE = "wayland";
    GBM_BACKEND = "nvidia-drm";
    __GLX_VENDOR_LIBRARY_NAME = "nvidia";
    __GL_GSYNC_ALLOWED = "1";
    __GL_VRR_ALLOWED = "1";
    CUDA_CACHE_PATH = "$HOME/.cache/nv"; # not ~/.nv
  };

  # Quickshell's wallpaper and lock screen read it from here.
  environment.etc."wallpaper.png".source = ./wallpaper.png;

  hardware = {
    bluetooth = {
      enable = true;
      powerOnBoot = true;
    };
    enableAllFirmware = true;
    graphics.enable = true;
    nvidia = {
      open = true;
      package = config.boot.kernelPackages.nvidiaPackages.stable;
    };
  };

  users.users.${user} = {
    isNormalUser = true;
    extraGroups = ["networkmanager" "wheel" "vboxusers" "gamemode"];
    shell = pkgs.zsh;
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIqnqCb9HNWRQ2zZYaGFXJJ85W4IKKA9U0rci1A3dMNa"
    ];
  };

  # No sudo password for wheel (just me).
  security.sudo.wheelNeedsPassword = false;

  # Rex server runs as me (so it reads ~/.config/rex) and is exposed to the
  # tailnet through tailscaled. The module's rex-tailscale-serve unit waits for
  # tailscaled, so the server is reachable after boot.
  services.rex = {
    enable = true;
    inherit user;
    group = "users";
    tailscaleServe.enable = true;
  };

  virtualisation.virtualbox.host.enable = true;

  system.stateVersion = "21.05";
}
