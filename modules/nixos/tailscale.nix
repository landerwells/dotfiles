{
  config,
  lib,
  user,
  ...
}: let
  # Local HTTP services published on the tailnet as
  # https://epictetus.<tailnet>.ts.net:<port>. They bind to 127.0.0.1, so
  # nothing here is reachable from the LAN.
  served = {
    calibre-web = config.services.calibre-web.listen.port;
    immich = config.services.immich.port;
    miniflux = 8081;
  };
  tailscale = lib.getExe config.services.tailscale.package;
in {
  age.secrets.tailscale-key.file = ../../secrets/tailscale-key.age;

  # Every tailnet device can reach every port; restrict with Tailscale ACLs.
  networking.firewall.trustedInterfaces = ["tailscale0"];

  services.resolved.enable = true;

  services.tailscale = {
    enable = true;
    authKeyFile = config.age.secrets.tailscale-key.path;
    useRoutingFeatures = "client";
    # Operator: the bar's Tailscale icon can take it up and down without sudo.
    extraSetFlags = ["--accept-dns=true" "--operator=${user}"];
  };

  systemd.services =
    lib.mapAttrs' (name: port:
      lib.nameValuePair "${name}-tailscale-serve" {
        wantedBy = ["multi-user.target"];
        after = ["tailscaled.service"];
        wants = ["tailscaled.service"];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          # tailscaled may still be starting ("unexpected state: NoState").
          Restart = "on-failure";
          RestartSec = 5;
          ExecStart = "${tailscale} serve --bg --https=${toString port} http://127.0.0.1:${toString port}";
          ExecStop = "${tailscale} serve --https=${toString port} off";
        };
      })
    served;
}
