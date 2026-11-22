{pkgs, ...}: {
  networking.firewall.trustedInterfaces = ["tailscale0"];

  services.resolved.enable = true;

  services.tailscale = {
    enable = true;
    useRoutingFeatures = "server";
    extraSetFlags = ["--accept-dns=true"];
  };
}
