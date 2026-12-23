pragma Singleton
import QtQuick
import Quickshell

// Omarchy's shell tokens (shell/Commons/Style.qml, default/themed/shell.toml.tpl)
// filled with Doom Gruvbox, the terminal's palette
// (~/.config/rex/themes/Doom Gruvbox vterm). hyprland.lua repeats accent for
// the active window border.
Singleton {
  readonly property string font: "JetBrainsMono Nerd Font"
  readonly property string sans: "Liberation Sans" // notification text, as Omarchy

  readonly property color bg: "#282828"
  readonly property color fg: "#ebdbb2"
  readonly property color accent: "#83a598" // blue, Omarchy gruvbox's accent role
  readonly property color urgent: "#fb4934"

  // Omarchy's type scale at base size 12
  readonly property int small: 11
  readonly property int body: 12
  readonly property int title: 14
  readonly property int heading: 16
  readonly property int display: 28

  readonly property int bar: 26
  readonly property int gap: 5    // half of Hyprland's gaps_out, Omarchy's edge gap
  readonly property int border: 2

  // Control states: hover is fg at 8%, its border fg at 25%
  readonly property color hover: Qt.alpha(fg, 0.08)
  readonly property color hoverBorder: Qt.alpha(fg, 0.25)
  readonly property color scrim: Qt.alpha(bg, 0.5)

  readonly property string wallpaper: "file:///etc/wallpaper.png"

  function glyph(codepoint) { return String.fromCodePoint(codepoint) }
}
