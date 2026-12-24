# Hourly pull of every repo on seneca (hosts/seneca/repos.nix) into
# /var/lib/seneca-backup. Pulled rather than pushed, so seneca cannot touch
# these copies. Nothing is pruned, and the reflog keeps what a force push
# replaced. Restore: git push --all / --tags to git@seneca:<name>.git
#
# It logs in with epictetus's host key, which systemd hands to an
# unprivileged dynamic user: no extra key to keep, and no root.
{
  lib,
  pkgs,
  ...
}: {
  systemd.services.seneca-backup = {
    description = "Pull the git repos on seneca";
    after = ["network-online.target" "tailscaled.service"];
    wants = ["network-online.target"];
    path = [pkgs.git pkgs.openssh];
    environment.GIT_SSH_COMMAND = ''ssh -i "$CREDENTIALS_DIRECTORY/key" -o IdentitiesOnly=yes -o BatchMode=yes'';
    serviceConfig = {
      Type = "oneshot";
      DynamicUser = true;
      StateDirectory = "seneca-backup";
      WorkingDirectory = "/var/lib/seneca-backup";
      LoadCredential = "key:/etc/ssh/ssh_host_ed25519_key";
    };
    script = lib.concatMapStrings (name: let
      dir = lib.escapeShellArg "${name}.git";
    in ''
      if [ -d ${dir} ]; then
        git -C ${dir} fetch --quiet
      else
        git clone --quiet --mirror git@seneca:${dir}
        git -C ${dir} config core.logAllRefUpdates always
      fi
    '') (lib.attrNames (import ../../hosts/seneca/repos.nix));
  };

  systemd.timers.seneca-backup = {
    wantedBy = ["timers.target"];
    timerConfig = {
      OnCalendar = "hourly";
      Persistent = true;
    };
  };
}
