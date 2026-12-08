{
  config,
  lib,
  inputs,
  pkgs,
  ...
}: let
  user = "landerwells";
  sshKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIqnqCb9HNWRQ2zZYaGFXJJ85W4IKKA9U0rci1A3dMNa"
  ];
in {
  imports = [
    ../../modules/shared
    ../../modules/nixos/services
  ];

  # Use the systemd-boot EFI boot loader.
  boot = {
    loader = {
      systemd-boot = {
        enable = true;
        configurationLimit = 42;
      };
      efi.canTouchEfiVariables = true;
    };
    initrd.availableKernelModules = ["xhci_pci" "ahci" "nvme" "usbhid" "usb_storage" "sd_mod"];
    initrd.kernelModules = [];
    kernelModules = ["kvm-intel"];
    extraModulePackages = [];

    # Gaming responsiveness: avoid expensive disk-swap clustering under memory pressure.
    kernel.sysctl = {
      "vm.page-cluster" = 0;
    };
  };

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/ecbccafc-ad68-4400-8217-842f581f6bd3";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/C449-E511";
    fsType = "vfat";
    options = ["fmask=0077" "dmask=0077"];
  };

  swapDevices = [
    {device = "/dev/disk/by-uuid/e4c1e732-6560-4742-b6da-ec24fa26134f";}
  ];

  # CS2 was forcing the machine into disk swap. Prefer fast compressed RAM swap
  # and keep the existing disk swap only as a low-priority fallback.
  zramSwap = {
    enable = true;
    algorithm = "zstd";
    memoryPercent = 100;
    priority = 100;
  };

  # intel_pstate only exposes "powersave" and "performance" on this CPU.
  # CS2 was running with every core on powersave, unlike typical Windows gaming mode.
  powerManagement.cpuFreqGovernor = "performance";

  # Hardware platform
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";

  documentation.man.cache.enable = true;

  networking = {
    networkmanager.enable = true;
    hostName = "epictetus";
    firewall.enable = true;
  };

  # Set your time zone.
  time.timeZone = "America/Chicago";

  # Select internationalisation properties.
  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {
    LC_ADDRESS = "en_US.UTF-8";
    LC_IDENTIFICATION = "en_US.UTF-8";
    LC_MEASUREMENT = "en_US.UTF-8";
    LC_MONETARY = "en_US.UTF-8";
    LC_NAME = "en_US.UTF-8";
    LC_NUMERIC = "en_US.UTF-8";
    LC_PAPER = "en_US.UTF-8";
    LC_TELEPHONE = "en_US.UTF-8";
    LC_TIME = "en_US.UTF-8";
  };

  # Turn on flag for proprietary software
  nix = {
    nixPath = ["nixos-config=/home/${user}/.local/share/src/nixos-config:/etc/nixos"];
    settings = {
      allowed-users = ["${user}"];
      trusted-users = ["@admin" "${user}"];
      trusted-public-keys = ["cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="];
    };

    package = pkgs.nix;
    extraOptions = ''
      experimental-features = nix-command flakes
    '';

    optimise.automatic = true;
  };

  programs = {
    gnupg.agent.enable = true;
    # Needed for anything GTK related
    dconf.enable = true;
    zsh.enable = true;

    hyprland = {
      enable = true;
      xwayland.enable = true;
    };

    sway = {
      enable = true;
      wrapperFeatures.gtk = true;
      extraOptions = ["--unsupported-gpu"]; # NVIDIA
      extraPackages = with pkgs; [
        swaylock
        swayidle
        i3status
        mako
        grim
        slurp
        wl-clipboard
        brightnessctl
      ];
    };

    # GTK and cursor theme, set once for every toolkit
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
      settings = {
        general = {
          renice = 10;
          softrealtime = "auto";
        };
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
  };

  # Video support
  hardware = {
    bluetooth.enable = true;
    bluetooth.powerOnBoot = true;

    enableAllFirmware = true;
    graphics.enable = true;

    # The system was staying on intel_pstate "powersave" while CS2 was running.
    # Match Windows' high-performance behavior for smoother frame pacing/input.
    cpu.intel.updateMicrocode = true;

    nvidia = {
      modesetting.enable = true; # Enable modesetting required by newer desktops
      powerManagement.enable = false;
      powerManagement.finegrained = false;
      open = true;
      nvidiaSettings = true;
      package = config.boot.kernelPackages.nvidiaPackages.stable;
    };
  };

  # It's me, it's you, it's everyone
  users.users = {
    ${user} = {
      isNormalUser = true;
      extraGroups = ["networkmanager" "wheel" "audio" "vboxusers" "gamemode"];
      home = "/home/landerwells";
      shell = pkgs.zsh;
      openssh.authorizedKeys.keys = sshKeys;
    };

    root = {
      openssh.authorizedKeys.keys = sshKeys;
    };
  };

  # Don't require password for users in `wheel` group for these commands
  security.sudo = {
    enable = true;
    extraRules = [
      {
        commands = [
          {
            command = "${pkgs.systemd}/bin/reboot";
            options = ["NOPASSWD"];
          }
          {
            command = "/run/current-system/sw/bin/nixos-rebuild";
            options = ["NOPASSWD"];
          }
        ];
        groups = ["wheel"];
      }
    ];
  };

  # Rex server runs as me (so it reads ~/.config/rex) and is exposed to the
  # tailnet through the host's tailscaled (modules/nixos/services/tailscale.nix).
  # The module's rex-tailscale-serve unit waits for tailscaled to connect, so
  # the server is reachable after boot without `rex server tailscale on`.
  services.rex = {
    enable = true;
    user = user;
    group = "users";
    tailscaleServe.enable = true;
  };

  services.immich.enable = true;
  services.immich.port = 2283;
  services.immich.host = "0.0.0.0";

  services.postgresql.package = pkgs.postgresql_16;

  # Packages and Fonts
  environment.systemPackages = (import ../../modules/nixos/packages.nix {inherit pkgs inputs;}) ++ [pkgs.adwaita-icon-theme];
  fonts.packages = import ../../modules/shared/fonts.nix {inherit pkgs inputs;};

  virtualisation.virtualbox.host.enable = true;

  system.stateVersion = "21.05";
}
