{
  config,
  pkgs,
  ...
}: {
  age.secrets.tailscale-key.file = ../../../secrets/tailscale-key.age;

  networking.firewall.trustedInterfaces = ["tailscale0"];

  services.resolved.enable = true;

  services.tailscale = {
    enable = true;
    authKeyFile = config.age.secrets.tailscale-key.path;
    useRoutingFeatures = "server";
    extraSetFlags = ["--accept-dns=true"];

    # Only if you use an OAuth client secret instead of a plain auth key:
    # extraUpFlags = ["--advertise-tags=tag:server"];
  };
}
