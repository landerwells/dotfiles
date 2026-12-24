# Vultr VPS: primary home of my git repos and of landerwells.com.
# Public: 80/443 only (web.nix). Everything else, SSH included, is tailnet-only.
# Break-glass: the Vultr console shows the GRUB menu, so an older generation
# can be booted without a password.
#
# From epictetus: `make install IP=<ip>` once, onto a stock Debian instance
# (wipes the disk), then `make deploy` for every change.
{
  config,
  inputs,
  modulesPath,
  user,
  ...
}: {
  imports = [
    (modulesPath + "/profiles/qemu-guest.nix")
    inputs.agenix.nixosModules.default
    inputs.disko.nixosModules.disko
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

  age.secrets.tailscale-key.file = ../../secrets/seneca-tailscale-key.age;

  services = {
    tailscale = {
      enable = true;
      # A Tailscale OAuth client secret (auth_keys scope, tag:vps), so a
      # reinstall needs no new key. Keys minted from it default to ephemeral.
      authKeyFile = config.age.secrets.tailscale-key.path;
      authKeyParameters = {
        ephemeral = false;
        preauthorized = true;
      };
      extraUpFlags = ["--advertise-tags=tag:vps"];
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
      experimental-features = ["nix-command" "flakes"];
      trusted-users = ["@wheel"]; # accept closures pushed by nixos-rebuild
    };
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 14d";
    };
    optimise.automatic = true;
  };

  zramSwap.enable = true;

  system.stateVersion = "27.05";
}
