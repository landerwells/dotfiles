# Every SSH public key in this repo, in one place.
# users: the key each machine logs in with (~/.ssh/id_ed25519.pub).
# hosts: each machine's own identity (/etc/ssh/ssh_host_ed25519_key.pub),
# used for known_hosts, as agenix recipients, and by services that log in
# as the machine itself.
{
  users = {
    macbook = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIqnqCb9HNWRQ2zZYaGFXJJ85W4IKKA9U0rci1A3dMNa";
    epictetus = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG9c1KuN1F8d6rH0lwQMcYA2jtvb82edNCBllqnkNpmq";
  };
  hosts = {
    epictetus = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFRNwmjK3SR1lGzE0jucAUV2I4xncJ86gJYwfGU80GKv";
    seneca = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOPLL/rHKMAs5nrENVIYCHwW0kBacErL3krBgRW/2Wrw";
  };
}
