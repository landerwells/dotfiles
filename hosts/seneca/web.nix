# landerwells.com: the static site, rsynced from ~/notes/html into
# /var/www/landerwells.com over the tailnet, and cgit for the public repos
# at /repos/, wearing the site's header and stylesheet.
# lenkasliftingclub.com: static, rsynced by sync.sh in its own repo.
{
  lib,
  pkgs,
  user,
  ...
}: let
  domain = "landerwells.com";
  club = "lenkasliftingclub.com";
  public = lib.filterAttrs (_: repo: repo.public or false) (import ./repos.nix);
in {
  networking.firewall.allowedTCPPorts = [80 443];

  security.acme.acceptTerms = true;

  services.nginx = {
    enable = true;
    recommendedTlsSettings = true;
    recommendedOptimisation = true;
    recommendedGzipSettings = true;

    virtualHosts = {
      ${domain} = {
        enableACME = true;
        forceSSL = true;
        root = "/var/www/${domain}";
        # Clean URLs (/about -> about.html), as in bin/site-preview.
        locations."/".tryFiles = "$uri $uri.html $uri/ =404";
        locations."= /repos/site.css".alias = "${./cgit.css}";
      };

      "www.${domain}" = {
        enableACME = true;
        forceSSL = true;
        globalRedirect = domain;
      };

      ${club} = {
        enableACME = true;
        forceSSL = true;
        root = "/var/www/${club}";
        locations."/".tryFiles = "$uri $uri.html $uri/ =404";
      };

      "www.${club}" = {
        enableACME = true;
        forceSSL = true;
        globalRedirect = club;
      };
    };
  };

  systemd.tmpfiles.rules = map (site: "d /var/www/${site} 0755 ${user} users -") [domain club];
  environment.systemPackages = [pkgs.rsync]; # receiving end of the site upload

  services.cgit.${domain} = {
    enable = false; # off for now; repos.nix still sets what it would list
    nginx.location = "/repos/";
    group = "git"; # read-only access to /var/lib/git (git.nix)
    # HTTPS clones see only the repos below: the module links just those
    # into the backend's project root, so no export-ok files are needed.
    gitHttpBackend.checkExportOkFiles = false;

    repos =
      lib.mapAttrs (name: repo: {
        path = "/var/lib/git/${name}.git";
        desc = repo.desc or "";
        defbranch = repo.branch or "master";
      })
      public;

    settings = {
      root-title = "Repos";
      header = "${../../stow/doom/.config/doom/header.html}";
      css = ["/repos/cgit.css" "/main.css" "/repos/site.css"];
      logo = "";
      clone-url = "https://${domain}/repos/$CGIT_REPO_URL git@seneca:$CGIT_REPO_URL.git";
      noplainemail = true;
      enable-index-owner = false;
      readme = [":README.md" ":README.org" ":README"];
      about-filter = "${pkgs.cgit}/lib/cgit/filters/about-formatting.sh";
    };
  };
}
