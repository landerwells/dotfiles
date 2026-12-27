{
  config,
  pkgs,
  user,
  ...
}: {
  # Nightly at 03:30 (or at next boot if the PC was off): update flake.lock,
  # and push it only if epictetus and seneca both build with it. Then both
  # switch to what is on GitHub: epictetus right after, seneca at 05:30.
  # Uncommitted or unpushed work in ~/dotfiles is never switched to.
  # Logs: journalctl -u flake-update -u nixos-upgrade
  system.autoUpgrade = {
    enable = true;
    flake = "github:landerwells/dotfiles";
    dates = "03:30";
    upgrade = false; # use flake.lock as pushed
  };

  systemd.services.nixos-upgrade = {
    requires = ["flake-update.service"];
    after = ["flake-update.service"];
  };

  systemd.services.flake-update = {
    description = "Update flake.lock and push it if every NixOS host builds";
    after = ["network-online.target"];
    wants = ["network-online.target"];
    path = [pkgs.git pkgs.openssh config.nix.package];
    serviceConfig = {
      Type = "oneshot";
      User = user;
      WorkingDirectory = "/home/${user}/dotfiles";
    };
    script = ''
      git pull --ff-only
      changes=$(nix flake update 2>&1)
      git diff --quiet flake.lock && exit 0
      if ! nix build --no-link \
        .#nixosConfigurations.epictetus.config.system.build.toplevel \
        .#nixosConfigurations.seneca.config.system.build.toplevel; then
        git restore flake.lock
        exit 1
      fi
      git commit --quiet -m "flake.lock: Update" -m "$changes" flake.lock
      git push --quiet
    '';
  };

  nix.gc = {
    automatic = true;
    dates = "weekly";
    options = "--delete-older-than 14d";
  };
  nix.optimise.automatic = true;
}
