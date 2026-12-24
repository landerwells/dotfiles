// Session lock: qs ipc call lock lock, or after 5 idle minutes. The screens
// go dark a minute later. Idle inhibitors (video, fullscreen games) hold both.
import QtQuick
import QtQuick.Effects
import Quickshell
import Quickshell.Io
import Quickshell.Services.Pam
import Quickshell.Wayland

Scope {
  id: root
  property string error: ""

  function lock() { session.locked = true }

  IpcHandler {
    target: "lock"
    function lock(): void { root.lock() }
  }

  IdleMonitor {
    timeout: 300
    onIsIdleChanged: if (isIdle) root.lock()
  }

  IdleMonitor {
    timeout: 360
    onIsIdleChanged: Quickshell.execDetached(["hyprctl", "dispatch",
      `hl.dsp.dpms({ action = "${isIdle ? "off" : "on"}" })`])
  }

  // security.pam.services.quickshell
  PamContext {
    id: pam
    config: "quickshell"
    property string password: ""
    onPamMessage: if (responseRequired) respond(password)
    onCompleted: result => {
      password = ""
      root.error = result === PamResult.Success ? "" : "Wrong password"
      if (result === PamResult.Success) session.locked = false
    }
  }

  WlSessionLock {
    id: session

    WlSessionLockSurface {
      color: Theme.bg

      Image {
        id: wallpaper
        anchors.fill: parent
        source: Theme.wallpaper
        fillMode: Image.PreserveAspectCrop
        visible: false
      }
      MultiEffect {
        anchors.fill: parent
        source: wallpaper
        autoPaddingEnabled: false
        blurEnabled: true
        blur: 1.0
        blurMax: 128
        blurMultiplier: 1.25
        contrast: -0.08
      }

      // Omarchy's lock: one field, its prompt inside it.
      Rectangle {
        anchors.centerIn: parent
        width: 381
        height: 67
        color: Qt.alpha(Theme.bg, 0.8)
        border { width: 3; color: root.error ? Theme.urgent : Theme.accent }

        TextInput {
          id: password
          anchors { fill: parent; margins: 12 }
          horizontalAlignment: TextInput.AlignHCenter
          verticalAlignment: TextInput.AlignVCenter
          focus: true
          echoMode: TextInput.Password
          passwordCharacter: "\u25CF"
          color: Theme.fg
          font { family: Theme.font; pixelSize: text ? 21 : 18 }
          enabled: !pam.active
          onTextEdited: root.error = ""
          onAccepted: {
            if (!text) return
            pam.password = text
            text = ""
            pam.start()
          }
        }

        Text {
          anchors.centerIn: parent
          visible: !password.text
          text: pam.active ? "Checking…" : root.error || "Enter Password"
          color: root.error ? Theme.urgent : Qt.alpha(Theme.fg, pam.active ? 1 : 0.66)
          font { family: Theme.font; pixelSize: 18 }
        }
      }
    }
  }
}
