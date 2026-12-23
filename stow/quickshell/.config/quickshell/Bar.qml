// Omarchy's bar: clear over the wallpaper, 26px.
// Left: menu, workspaces. Center: indicators, clock. Right: tray, tailscale,
// bluetooth, network, volume. Status icons open a floating TUI.
import QtQuick
import Quickshell
import Quickshell.Bluetooth
import Quickshell.Hyprland
import Quickshell.Networking
import Quickshell.Services.Pipewire
import Quickshell.Services.SystemTray
import Quickshell.Widgets

Variants {
  id: root
  property bool dnd: false
  model: Quickshell.screens

  PanelWindow {
    id: bar
    required property var modelData
    screen: modelData
    anchors { top: true; left: true; right: true }
    implicitHeight: Theme.bar
    color: "transparent"

    readonly property var monitor: Hyprland.monitorFor(screen)
    readonly property var sink: Pipewire.defaultAudioSink
    PwObjectTracker { objects: [bar.sink] }

    SystemClock { id: clock; precision: SystemClock.Minutes }

    // A TUI in a floating terminal (TUI.float in hyprland.lua) that Esc closes.
    function float(cmd) {
      Quickshell.execDetached(["ghostty", "--class=TUI.float", "--keybind=escape=close_surface", "-e"].concat(cmd))
    }

    // Workspaces 1-5 always, then any others open on this monitor. The shown
    // one is a square, empty ones are dimmed.
    readonly property var workspaceIds: {
      const ids = [1, 2, 3, 4, 5]
      for (const ws of Hyprland.workspaces.values)
        if (ws.id > 5 && ws.monitor?.name === screen.name) ids.push(ws.id)
      return ids.sort((a, b) => a - b)
    }

    Row {
      anchors { left: parent.left; leftMargin: 8; top: parent.top; bottom: parent.bottom }

      BarButton {
        glyph: 0xF313 // NixOS
        onActivated: Quickshell.execDetached(["qs", "ipc", "call", "launcher", "toggle"])
      }

      Repeater {
        model: bar.workspaceIds

        BarButton {
          required property int modelData
          readonly property var workspace: Hyprland.workspaces.values.find(ws => ws.id === modelData) ?? null
          readonly property bool shown: bar.monitor?.activeWorkspace?.id === modelData
          width: 20
          text: shown ? Theme.glyph(0xF14FB) : String(modelData % 10)
          opacity: shown || workspace?.toplevels.values.length > 0 ? 1 : 0.5
          color: workspace?.urgent ? Theme.urgent : Theme.fg
          onActivated: Hyprland.dispatch(`hl.dsp.focus({ workspace = ${modelData} })`)
        }
      }
    }

    Row {
      anchors { horizontalCenter: parent.horizontalCenter; top: parent.top; bottom: parent.bottom }
      spacing: 8

      BarButton { glyph: 0xF009B; color: Theme.urgent; visible: root.dnd } // bell off
      BarButton { text: Qt.formatDateTime(clock.date, "dddd hh:mm AP"); width: implicitWidth }
    }

    Row {
      anchors { right: parent.right; rightMargin: 8; top: parent.top; bottom: parent.bottom }

      Repeater {
        model: SystemTray.items

        MouseArea {
          id: trayItem
          required property SystemTrayItem modelData
          width: 27
          height: parent.height
          acceptedButtons: Qt.LeftButton | Qt.RightButton
          onClicked: mouse => {
            if (mouse.button === Qt.LeftButton && !modelData.onlyMenu) modelData.activate()
            else if (modelData.hasMenu) modelData.display(bar, x, height)
          }

          IconImage {
            anchors.centerIn: parent
            source: trayItem.modelData.icon
            implicitSize: 12
          }
        }
      }

      // Omarchy's Tailscale mark, struck through when down.
      // Click: peers. Right click: up/down.
      MouseArea {
        visible: Tailscale.available
        width: 27
        height: parent.height
        acceptedButtons: Qt.LeftButton | Qt.RightButton
        onClicked: mouse => mouse.button === Qt.RightButton ? Tailscale.toggle()
          : bar.float(["watch", "-t", "-n", "2", "tailscale", "status"])

        Item {
          id: mark
          readonly property real dot: 3
          anchors.centerIn: parent
          width: 12
          height: 12

          Repeater {
            model: 9
            Rectangle {
              required property int index
              x: index % 3 * (mark.width - mark.dot) / 2
              y: Math.floor(index / 3) * (mark.height - mark.dot) / 2
              width: mark.dot
              height: mark.dot
              radius: mark.dot / 2
              color: Theme.fg
              opacity: [3, 4, 5, 7].includes(index) ? 1 : 0.24
            }
          }
          Rectangle {
            visible: !Tailscale.running
            anchors.centerIn: parent
            width: parent.width * 1.22
            height: 2
            radius: 1
            color: Theme.fg
            rotation: -45
          }
        }
      }

      BarButton {
        readonly property var adapter: Bluetooth.defaultAdapter
        visible: adapter !== null
        glyph: !adapter?.enabled ? 0xF00B2
          : Bluetooth.devices.values.some(d => d.connected) ? 0xF00B1 : 0xF00AF
        onActivated: bar.float(["bluetui"])
      }

      BarButton {
        readonly property var up: Networking.devices.values.filter(d => d.connected)
        glyph: up.some(d => d.type === DeviceType.Wifi) ? 0xF0928
          : up.length > 0 ? 0xF0200 : 0xF092E
        onActivated: bar.float(["nmtui"])
      }

      BarButton {
        readonly property var audio: bar.sink?.audio ?? null
        visible: audio !== null
        glyph: !audio || audio.muted ? 0xF075F
          : audio.volume > 0.66 ? 0xF057E : audio.volume > 0.33 ? 0xF0580 : 0xF057F
        onActivated: bar.float(["wiremix"])
      }
    }
  }

  // A glyph or a word in the bar, Omarchy's 27px icon slot.
  component BarButton: Text {
    property int glyph: 0
    signal activated()
    width: 27
    height: parent.height
    text: glyph ? Theme.glyph(glyph) : ""
    color: Theme.fg
    horizontalAlignment: Text.AlignHCenter
    verticalAlignment: Text.AlignVCenter
    font { family: Theme.font; pixelSize: glyph ? 13 : Theme.body }
    MouseArea { anchors.fill: parent; onClicked: parent.activated() }
  }
}
