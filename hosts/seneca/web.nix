# landerwells.com: the static site, rsynced from ~/notes/html into
# /var/www/landerwells.com over the tailnet, and cgit for the public repos
# at /repos/, wearing the site's header and stylesheet.
# lenkasliftingclub.com: static, rsynced by sync.sh in its own repo.
#
# Both count readers as Bear Blog does, with CSS and no JavaScript:
# https://herman.bearblog.dev/how-bear-does-analytics-with-css/
# nginx adds a body:hover rule to every page that fetches /hit, which bots
# don't do. `site-stats <site>` reads the hits with GoAccess.
{
  lib,
  pkgs,
  user,
  ...
}: let
  domain = "landerwells.com";
  club = "lenkasliftingclub.com";
  public = lib.filterAttrs (_: repo: repo.public or false) (import ./repos.nix);

  # The hit carries the site the reader came from; its Referer header is
  # the page read, which the log records as the request.
  counted = site: {
    extraConfig = ''
      sub_filter '</head>' '<style>body:hover{border-image:url("/hit?r=$ref_origin")}</style></head>';
    '';
    locations."= /hit".extraConfig = ''
      access_log /var/log/nginx/hits-${site}.log hits;
      add_header Cache-Control no-store; # count every page, not just the first
      empty_gif;
    '';
  };
in {
  networking.firewall.allowedTCPPorts = [80 443];

  security.acme.acceptTerms = true;

  # rsync (in modules/shared) is the receiving end of the site uploads.
  systemd.tmpfiles.rules = map (site: "d /var/www/${site} 0755 ${user} users -") [domain club];

  # site-stats landerwells.com: the last 30 days in the terminal. Add
  # `-o html > report.html` for a page.
  users.users.${user}.extraGroups = ["nginx"]; # read /var/log/nginx
  environment.systemPackages = [
    (pkgs.writeShellApplication {
      name = "site-stats";
      runtimeInputs = [pkgs.goaccess];
      text = ''
        site=''${1:?usage: site-stats <site> [goaccess options]}
        shift
        exec goaccess /var/log/nginx/hits-"$site".log* \
          --log-format=COMBINED --ignore-crawlers --anonymize-ip \
          --ignore-panel=HOSTS --hide-referrer="*$site" "$@"
      '';
    })
  ];

  services = {
    nginx = {
      enable = true;
      recommendedTlsSettings = true;
      recommendedOptimisation = true;
      recommendedGzipSettings = true;

      # $ref_origin goes into pages, so only an origin made of safe characters
      # gets through: never a path, quote or bracket. Common, not append:
      # the vhosts use what it defines.
      commonHttpConfig = ''
        map $http_referer $ref_origin {
          default "";
          "~*^(https?://[a-z0-9.-]+(?::[0-9]+)?)(?:/|$)" $1;
        }
        log_format hits '$remote_addr - - [$time_local] "GET $http_referer HTTP/1.1" 200 0 "$arg_r" "$http_user_agent"';
      '';

      virtualHosts = {
        ${domain} = lib.recursiveUpdate (counted domain) {
          enableACME = true;
          forceSSL = true;
          root = "/var/www/${domain}";
          # Clean URLs (/about -> about.html), as in bin/site-preview.
          locations."/" = {
            tryFiles = "$uri $uri.html $uri/ =404";
            # One URL per page for search engines: /index and /about.html
            # redirect to / and /about. $request_uri is the URL as asked,
            # so the index module's own rewrite to index.html doesn't loop.
            extraConfig = ''
              if ($request_uri ~ "^([^?]*/)index(\.html)?(\?|$)") { return 301 $1; }
              if ($request_uri ~ "^([^?]*)\.html(\?|$)") { return 301 $1; }
            '';
          };
          locations."= /repos/site.css".alias = "${./cgit.css}";
        };

        "www.${domain}" = {
          enableACME = true;
          forceSSL = true;
          globalRedirect = domain;
        };

        ${club} = lib.recursiveUpdate (counted club) {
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

    # Raw IPs, in these and every other nginx log, last 30 days (not 26 weeks).
    logrotate.settings.nginx = {
      frequency = "daily";
      rotate = 30;
    };

    cgit.${domain} = {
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
  };
}
