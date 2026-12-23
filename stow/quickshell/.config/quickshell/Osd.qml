// Omarchy's OSD: a card near the bottom when the volume or mute changes.
import QtQuick
import Quickshell
import Quickshell.Services.Pipewire
import Quickshell.Wayland

Scope {
  id: root
  readonly property var audio: Pipewire.defaultAudioSink?.audio ?? null
  property bool shown: false

  PwObjectTracker { objects: [Pipewire.defaultAudioSink] }

  // Changes from the sink first binding are not the user's.
  Timer { id: settle; interval: 1000; running: true }
  Timer { id: hide; interval: 1500; onTriggered: root.shown = false }

  function show() {
    if (settle.running) return
    shown = true
    hide.restart()
  }

  Connections {
    target: root.audio
    function onVolumeChanged() { root.show() }
    function onMutedChanged() { root.show() }
  }

  PanelWindow {
    visible: root.shown && root.audio !== null
    anchors.bottom: true
    margins.bottom: 67
    implicitWidth: card.width
    implicitHeight: card.height
    exclusiveZone: 0
    color: "transparent"
    WlrLayershell.layer: WlrLayer.Overlay
    mask: Region {} // clicks go through

    Rectangle {
      id: card
      readonly property real level: root.audio?.muted ? 0 : Math.min(1, root.audio?.volume ?? 0)
      width: row.implicitWidth + 32 + Theme.border * 2
      height: Theme.display + 32 + Theme.border * 2
      color: Theme.bg
      border { width: Theme.border; color: Theme.accent }

      Row {
        id: row
        anchors.centerIn: parent
        spacing: 16

        Text {
          anchors.verticalCenter: parent.verticalCenter
          text: Theme.glyph(root.audio?.muted ? 0xF075F
            : card.level > 0.66 ? 0xF057E : card.level > 0.33 ? 0xF0580 : 0xF057F)
          color: Theme.fg
          font { family: Theme.font; pixelSize: Theme.display }
        }
        Rectangle {
          anchors.verticalCenter: parent.verticalCenter
          width: 142
          height: 6
          color: Qt.alpha(Theme.fg, 0.45)
          Rectangle { width: parent.width * card.level; height: parent.height; color: Theme.accent }
        }
        Text {
          anchors.verticalCenter: parent.verticalCenter
          width: 40
          horizontalAlignment: Text.AlignRight
          text: `${Math.round(card.level * 100)}%`
          color: Theme.fg
          font { family: Theme.font; pixelSize: Theme.title }
        }
      }
    }
  }
}
