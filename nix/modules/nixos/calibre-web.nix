{user, ...}: {
  # Library lives in /srv/books (group-writable so desktop Calibre and the
  # web service share it). Served on the tailnet by tailscale.nix (OPDS at /opds).
  systemd.tmpfiles.settings.books."/srv/books".d = {
    inherit user;
    group = "users";
    mode = "2775";
  };

  services.calibre-web = {
    enable = true;
    group = "users";
    listen.ip = "127.0.0.1";
    listen.port = 8083;
    options = {
      calibreLibrary = "/srv/books";
      enableBookUploading = true;
    };
  };
}
