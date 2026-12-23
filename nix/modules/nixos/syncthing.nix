{user, ...}: let
  home = "/home/${user}";
in {
  services.syncthing = {
    enable = true;
    inherit user;
    group = "users";
    dataDir = "${home}/.local/share/syncthing";
    configDir = "${home}/.config/syncthing";
    openDefaultPorts = true;
    settings = {
      devices = {
        "seneca".id = "WPUHMTB-BQFLEL4-Q5IU2HN-DXQKESN-J342RSF-U7V6YMG-IWZLC2X-4QAESQM";
        "macos".id = "JFSZU24-XA7JTXO-ZMZXO4L-KBDSOMA-2M74Y4X-GSO3EMF-YSMFDRR-AJG4XAW";
        "hisense".id = "S4IKJUJ-NDJOT55-CHXXW4J-LKNWGSE-WATITGO-6YHWQZH-QI5TIXR-SBDFQQS";
      };
      # dotfiles move between machines through git, not Syncthing: syncing a
      # live .git corrupted it (conflict copies inside .git/objects).
      folders = {
        "notes" = {
          path = "${home}/notes";
          devices = ["macos"];
        };
      };
    };
  };
}
