// Omarchy's notification cards, top right; click runs the default action,
// right click dismisses.
// IPC: qs ipc call notifications dismiss | dismissAll | activate | toggleDnd
// Do not disturb drops everything but critical notifications.
import QtQuick
import Quickshell
import Quickshell.Io
import Quickshell.Services.Notifications
import Quickshell.Wayland
import Quickshell.Widgets

Scope {
  id: root
  property bool dnd: false
  property var arrivals: ({}) // id -> ms, for the age
  readonly property var shown: server.trackedNotifications.values

  NotificationServer {
    id: server
    actionsSupported: true
    imageSupported: true
    onNotification: n => {
      n.tracked = !root.dnd || n.urgency === NotificationUrgency.Critical
      root.arrivals[n.id] = Date.now()
      n.closed.connect(() => delete root.arrivals[n.id])
    }
  }

  IpcHandler {
    target: "notifications"
    function dismiss(): void { root.shown[root.shown.length - 1]?.dismiss() }
    function dismissAll(): void { root.shown.slice().forEach(n => n.dismiss()) }
    // The newest one's click, e.g. "edit" on a screenshot.
    function activate(): void { root.shown[root.shown.length - 1]?.actions.find(a => a.identifier === "default")?.invoke() }
    function toggleDnd(): void { root.dnd = !root.dnd }
  }

  SystemClock { id: clock; precision: SystemClock.Minutes }

  PanelWindow {
    anchors { top: true; right: true }
    margins { top: Theme.gap; right: Theme.gap }
    WlrLayershell.layer: WlrLayer.Overlay
    exclusiveZone: 0
    implicitWidth: 380
    implicitHeight: Math.max(1, list.implicitHeight)
    color: "transparent"
    visible: root.shown.length > 0

    Column {
      id: list
      width: parent.width
      spacing: Theme.gap

      Repeater {
        model: server.trackedNotifications

        Rectangle {
          id: card
          required property Notification modelData
          readonly property bool critical: modelData.urgency === NotificationUrgency.Critical
          readonly property bool hasBody: modelData.body !== ""
          readonly property int padY: hasBody ? 10 : 7
          width: list.width
          height: Math.max(icon.height, text.implicitHeight) + padY * 2 + Theme.border * 2
          color: Theme.bg
          border { width: Theme.border; color: critical ? Theme.urgent : Theme.accent }

          // Nothing while fresh, then minutes, then the time.
          function age() {
            const t = root.arrivals[modelData.id] ?? clock.date.getTime()
            const s = (clock.date.getTime() - t) / 1000
            return s < 300 ? "" : s < 3600 ? `${Math.round(s / 60)}m` : Qt.formatTime(new Date(t), "hh:mm")
          }

          Timer {
            running: !card.critical && !mouse.containsMouse
            interval: card.modelData.expireTimeout > 0 ? card.modelData.expireTimeout : 5000
            onTriggered: card.modelData.expire()
          }

          Rectangle {
            anchors { fill: parent; margins: Theme.border }
            color: Theme.hover
            visible: mouse.containsMouse
          }

          IconImage {
            id: icon
            readonly property string src: card.modelData.image
              || (card.modelData.appIcon ? Quickshell.iconPath(card.modelData.appIcon, true) : "")
            x: Theme.border + 12
            y: Theme.border + card.padY
            visible: src !== ""
            width: visible ? 40 : 0
            height: width
            source: src
            implicitSize: 40
          }

          Column {
            id: text
            anchors {
              left: icon.right; leftMargin: icon.visible ? 12 : 0
              right: parent.right; rightMargin: Theme.border + 12
              top: parent.top; topMargin: Theme.border + card.padY
            }
            spacing: 3

            Item {
              width: parent.width
              height: summary.implicitHeight

              CardText {
                id: summary
                width: parent.width - (when.text ? when.implicitWidth + 8 : 0)
                text: card.modelData.summary
                font.bold: true
                maximumLineCount: 3
              }
              Text {
                id: when
                anchors { right: parent.right; verticalCenter: summary.verticalCenter }
                text: card.age()
                color: Qt.darker(Theme.fg, 1.4)
                font { family: Theme.font; pixelSize: Theme.small }
              }
            }

            CardText {
              visible: card.hasBody
              text: card.modelData.body
              color: Qt.darker(Theme.fg, 1.15)
              maximumLineCount: 3
            }
          }

          MouseArea {
            id: mouse
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            onClicked: event => {
              const action = card.modelData.actions.find(a => a.identifier === "default")
              if (event.button === Qt.LeftButton && action) action.invoke()
              else card.modelData.dismiss()
            }
          }
        }
      }
    }
  }

  component CardText: Text {
    width: parent.width
    color: Theme.fg
    font { family: Theme.sans; pixelSize: Theme.title }
    textFormat: Text.PlainText
    wrapMode: Text.Wrap
    elide: Text.ElideRight
  }
}
