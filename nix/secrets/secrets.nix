let
  landerwells = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG9c1KuN1F8d6rH0lwQMcYA2jtvb82edNCBllqnkNpmq landerwells@gmail.com";

  host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFRNwmjK3SR1lGzE0jucAUV2I4xncJ86gJYwfGU80GKv root@nixos"; # /etc/ssh/ssh_host_ed25519_key.pub
in {
  "tailscale-key.age".publicKeys = [landerwells host];
}
