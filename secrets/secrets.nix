# agenix recipients. Edit secrets on epictetus: its user key decrypts them all.
let
  inherit (import ../keys.nix) users hosts;
in {
  "tailscale-key.age".publicKeys = [users.epictetus hosts.epictetus];
  # seneca's own host key: not used by any system, only by `make install`,
  # which puts it back on every reinstall.
  "seneca-host-key.age".publicKeys = [users.epictetus users.macbook];
  # Vultr API key: not used by any system, only by hand with vultr-cli.
  "vultr-api-key.age".publicKeys = [users.epictetus users.macbook];
  # Tailscale API key: not used by any system, only by hand.
  "tailscale-api-key.age".publicKeys = [users.epictetus users.macbook];
}
