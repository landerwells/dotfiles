# Git repositories on seneca: git@seneca:<name>.git over the tailnet.
# Public ones are also browsable and clonable at landerwells.com/repos/.
# Adding one here creates it on the next deploy; removing one deletes
# nothing. branch defaults to master.
{
  dotfiles = {
    public = true;
    desc = "NixOS, nix-darwin and dotfiles";
  };
  CHIP-8-emulator = {
    public = true;
    branch = "main";
    desc = "A modern, hand-written CHIP-8 emulator written in C";
  };
  landerwells = {
    public = true;
    branch = "main";
  };
  marble_madness_zig = {
    public = true;
    desc = "Marble Madness clone written in Zig";
  };
  "folgezett.el" = {
    public = true;
    desc = "Luhmann-style folgezettel IDs for Org-Roam";
  };
  opengl_cpp.public = true;

  "lenkasliftingclub.com" = {};
  resume = {};
  advent_of_code_rust = {};
  aoc.branch = "main";
  org-roam-notes.branch = "main";
  "landerwells.github.io" = {};
  Notes.branch = "main";
  shire_blocker = {};
  game_rust = {};
  advent_of_rust = {};
  long_square_root = {};
  data_structures = {};
  procedural_animation_rust = {};
  CS-222.branch = "main";
  c_programming.branch = "main";
  advent_of_code.branch = "main";
  RustGame = {};
  CS-426.branch = "main";
  Rustify = {};
  CS-228.branch = "main";
  CS-344.branch = "main";
  CS-122 = {};
}
