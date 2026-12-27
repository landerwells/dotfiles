# Vultr VPS: primary home of my git repos and of landerwells.com.
# Public: 80/443 only (web.nix). Everything else (SSH, Rex) is tailnet-only.
# Break-glass: the Vultr console shows the GRUB menu, so an older generation
# can be booted without a password.
#
# From epictetus: `make install IP=<ip>` once, onto a stock Debian instance
# (wipes the disk), then `make deploy` for every change.
{
  inputs,
  modulesPath,
  pkgs,
  user,
  ...
}: {
  imports = [
    (modulesPath + "/profiles/minimal.nix") # no docs or desktop defaults
    (modulesPath + "/profiles/qemu-guest.nix")
    inputs.disko.nixosModules.disko
    inputs.rex.nixosModules.default
    ../../modules/shared
    ./disko.nix
    ./git.nix
    ./web.nix
  ];

  # disko adds the disk to grub.devices (it has an EF02 partition). The
  # layout boots under both BIOS and UEFI.
  boot.loader.grub = {
    efiSupport = true;
    efiInstallAsRemovable = true;
    configurationLimit = 10;
  };

  nixpkgs.hostPlatform = "x86_64-linux";
  time.timeZone = "UTC";

  networking = {
    hostName = "seneca";
    firewall.interfaces.tailscale0.allowedTCPPorts = [22];
  };

  services = {
    # Joined once by hand after an install (set openssh.openFirewall = true
    # and open port 22 at Vultr until then):
    #   sudo tailscale up --advertise-tags=tag:vps
    tailscale.enable = true;

    # Terminal sessions from my phone and computers, tailnet only (port 7297).
    rex = {
      enable = true;
      inherit user;
      group = "users";
      tailscaleServe.enable = true;
      # A tagged host has no owner to admit, so admit whoever the Tailscale
      # policy lets in: only my own devices.
      tailnetAllowIdentified = true;
    };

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

    journald.settings.Journal.SystemMaxUse = "200M";
  };

  users = {
    mutableUsers = false;
    users.${user} = {
      isNormalUser = true;
      extraGroups = ["wheel"];
      shell = pkgs.zsh;
      # Each of my machines logs in with its own key.
      openssh.authorizedKeys.keys = builtins.attrValues (import ../../keys.nix).users;
    };
  };

  # Key-only SSH, so no password to ask for; deploys need root.
  security.sudo = {
    execWheelOnly = true;
    wheelNeedsPassword = false;
  };

  nix = {
    settings = {
      trusted-users = ["@wheel"]; # accept closures pushed by nixos-rebuild
    };
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 14d";
    };
    optimise.automatic = true;
  };

  # Nightly, after epictetus has pushed a flake.lock that builds
  # (maintenance.nix). This also undoes a `make deploy` of unpushed work.
  system.autoUpgrade = {
    enable = true;
    flake = "github:landerwells/dotfiles";
    dates = "05:30 America/Chicago";
    upgrade = false; # use flake.lock as pushed
    allowReboot = true; # for new kernels
  };

  zramSwap.enable = true;

  system.stateVersion = "27.05";
}
