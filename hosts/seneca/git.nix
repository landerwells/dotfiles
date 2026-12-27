# Bare repos in /var/lib/git, served over SSH by git-shell (no interactive
# login). Group git (cgit) can read them; only the git user can write.
{
  config,
  lib,
  pkgs,
  user,
  ...
}: {
  users.users.git = {
    isSystemUser = true;
    group = "git";
    home = "/var/lib/git";
    createHome = true;
    homeMode = "750";
    shell = "${pkgs.git}/bin/git-shell";
    # restrict: no port forwarding or terminal, which git-shell alone
    # would still allow. Pushes and pulls are unaffected.
    openssh.authorizedKeys.keys = map (key: "restrict ${key}") (
      config.users.users.${user}.openssh.authorizedKeys.keys
      # epictetus's hourly backup pull logs in as the machine itself
      # (modules/nixos/seneca-backup.nix).
      ++ [(import ../../keys.nix).hosts.epictetus]
    );
  };
  users.groups.git = {};

  systemd.services.git-repos = {
    description = "Create the repos listed in repos.nix";
    wantedBy = ["multi-user.target"];
    path = [pkgs.git];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      User = "git";
      Group = "git";
      WorkingDirectory = "/var/lib/git";
    };
    script = lib.concatLines (lib.mapAttrsToList (name: repo: let
        dir = lib.escapeShellArg "${name}.git";
      in "[ -d ${dir} ] || git init --quiet --bare --initial-branch=${repo.branch or "master"} ${dir}")
      (import ./repos.nix));
  };
}
