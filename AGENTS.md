# Personal dotfiles

All configuration should be simple, secure, idiomatic, and native.

Simple: Net minimal code, easy to understand.

Secure: Audited, capable of being a public repo with no secrets visible, and a
minimal attack surface area.

Idiomatic: Follows conventions and proper patters.

Native: Uses built-in features wherever possible, opting for bespoke code or
configuration only when there are no off-the-shelf options.

# Hosts

epictetus: NixOS PC

Macbook: Nix Darwin

seneca: NixOS VPS on Vultr: primary home of the git repos, and landerwells.com

epictetus and the Macbook are running rex servers

# Commands

`make` lists them: switch, build, rollback, update, check, fmt, and for
seneca deploy, install and secret. Use the Makefile rather than raw
rebuild commands.

# Packages and dotfiles

Two tiers, so every machine feels the same without seneca carrying a desktop:

- Core, every host: packages in `modules/shared/default.nix`, dotfiles in
  `STOW` in the Makefile. Core dotfiles may only rely on core packages.
- Workstation, the Macbook and epictetus: `modules/shared/workstation.nix`.
  GUI apps go in `modules/nixos/packages.nix` or the Macbook's Homebrew casks,
  and their dotfiles in the per-host `STOW +=` lines.

`make link` links the dotfiles; `make switch` and `make deploy` run it.
seneca's ~/dotfiles is a copy that every deploy overwrites: never edit it there.

# References

Looking at others work is important. Dustin Lyons repository is the one this was
originally born out of. 

- https://github.com/dustinlyons/nixos-config
- https://github.com/mitchellh/nixos-config
- https://github.com/hlissner/dotfiles
- https://github.com/omacom/omarchy
