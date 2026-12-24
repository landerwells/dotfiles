{
  config,
  pkgs,
  user,
  ...
}: let
  flake = "/home/${user}/dotfiles";
in {
  # Nightly at 03:30 (or at next boot if the PC was off): bump flake.lock as me
  # and commit it, then build and switch to the result.
  # Logs: journalctl -u flake-update -u nixos-upgrade
  system.autoUpgrade = {
    enable = true;
    flake = "${flake}#${config.networking.hostName}";
    dates = "03:30";
    upgrade = false; # inputs come from flake-update below, not --upgrade
  };

  systemd.services.nixos-upgrade = {
    requires = ["flake-update.service"];
    after = ["flake-update.service"];
  };

  # nixos-upgrade runs as root on a repo I own, which git refuses unless safe.
  programs.git = {
    enable = true;
    config.safe.directory = flake;
  };

  systemd.services.flake-update = {
    description = "Update and commit ${flake}/flake.lock";
    after = ["network-online.target"];
    wants = ["network-online.target"];
    path = [pkgs.git config.nix.package];
    serviceConfig = {
      Type = "oneshot";
      User = user;
      WorkingDirectory = flake;
      ExecStart = "${config.nix.package}/bin/nix flake update --commit-lock-file";
    };
  };

  nix.gc = {
    automatic = true;
    dates = "weekly";
    options = "--delete-older-than 14d";
  };
  nix.optimise.automatic = true;
}
