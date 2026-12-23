// The desktop around Hyprland in one Quickshell process, styled after
// Omarchy's shell: wallpaper, bar, notifications, volume OSD, launcher, lock. Started from hyprland.lua.
// IPC: qs ipc show (launcher, lock, notifications)
import QtQuick
import Quickshell
import Quickshell.Wayland

ShellRoot {
  // Wallpaper
  Variants {
    model: Quickshell.screens

    PanelWindow {
      required property var modelData
      screen: modelData
      WlrLayershell.layer: WlrLayer.Background
      exclusionMode: ExclusionMode.Ignore
      anchors { top: true; bottom: true; left: true; right: true }

      Image {
        anchors.fill: parent
        source: Theme.wallpaper
        fillMode: Image.PreserveAspectCrop
      }
    }
  }

  Bar { dnd: notifications.dnd }
  Notifications { id: notifications }
  Osd {}
  Launcher {}
  Lock {}
}
