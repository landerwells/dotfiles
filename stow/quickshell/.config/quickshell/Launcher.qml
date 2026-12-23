// Omarchy's launcher card over a dimmed screen. Type to filter, arrows to
// move, Enter to run, Esc or a click outside to close.
import QtQuick
import Quickshell
import Quickshell.Io
import Quickshell.Wayland
import Quickshell.Widgets

PanelWindow {
  id: launcher
  visible: false
  anchors { top: true; bottom: true; left: true; right: true }
  color: Theme.scrim
  WlrLayershell.layer: WlrLayer.Overlay
  WlrLayershell.keyboardFocus: WlrKeyboardFocus.Exclusive
  WlrLayershell.namespace: "launcher"
  exclusionMode: ExclusionMode.Ignore

  IpcHandler {
    target: "launcher"
    function toggle(): void {
      search.text = ""
      launcher.visible = !launcher.visible
    }
  }

  function launch(entry) {
    visible = false
    entry?.execute()
  }

  MouseArea { anchors.fill: parent; onClicked: launcher.visible = false }

  Rectangle {
    id: card
    readonly property int pad: 14
    anchors.centerIn: parent
    width: 420
    height: pad * 2 + 34 + 8 + Math.min(apps.count, 8) * 50
    color: Qt.alpha(Theme.bg, 0.95)
    border { width: Theme.border; color: Theme.fg }

    MouseArea { anchors.fill: parent } // keep clicks inside from closing

    TextInput {
      id: search
      anchors { left: parent.left; right: parent.right; top: parent.top; margins: card.pad; leftMargin: card.pad + 8 }
      height: 34
      verticalAlignment: TextInput.AlignVCenter
      focus: true
      color: Theme.fg
      font { family: Theme.font; pixelSize: Theme.heading }
      onTextChanged: apps.currentIndex = 0
      Keys.onEscapePressed: launcher.visible = false
      Keys.onUpPressed: apps.decrementCurrentIndex()
      Keys.onDownPressed: apps.incrementCurrentIndex()
      onAccepted: launcher.launch(apps.model[apps.currentIndex])

      Text {
        anchors.verticalCenter: parent.verticalCenter
        visible: !search.text
        text: "Search…"
        color: Theme.fg
        opacity: 0.58
        font: search.font
      }
    }

    ListView {
      id: apps
      anchors { left: parent.left; right: parent.right; top: search.bottom; bottom: parent.bottom; margins: card.pad; topMargin: 8 }
      clip: true
      highlightMoveDuration: 0
      model: DesktopEntries.applications.values
        .filter(e => !e.noDisplay && e.name.toLowerCase().includes(search.text.toLowerCase()))
        .sort((a, b) => a.name.localeCompare(b.name))

      highlight: Rectangle {
        color: Theme.hover
        border { width: 1; color: Theme.hoverBorder }
      }

      delegate: Item {
        id: row
        required property DesktopEntry modelData
        required property int index
        width: apps.width
        height: 50

        IconImage {
          id: icon
          anchors { left: parent.left; leftMargin: 14; verticalCenter: parent.verticalCenter }
          source: Quickshell.iconPath(row.modelData.icon, "application-x-executable")
          implicitSize: 24
        }
        Text {
          anchors { left: icon.right; leftMargin: 12; right: parent.right; rightMargin: 8; verticalCenter: parent.verticalCenter }
          text: row.modelData.name
          color: row.ListView.isCurrentItem ? Theme.accent : Theme.fg
          font { family: Theme.font; pixelSize: Theme.heading }
          elide: Text.ElideRight
        }

        MouseArea {
          anchors.fill: parent
          hoverEnabled: true
          onEntered: apps.currentIndex = row.index
          onClicked: launcher.launch(row.modelData)
        }
      }
    }
  }
}
