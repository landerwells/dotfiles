pragma Singleton
import QtQuick
import Quickshell
import Quickshell.Io

// Tailscale's backend state, pushed by tailscaled rather than polled:
// `watch-ipn --initial` prints the current state, then every change.
// Down needs the user to be tailscaled's operator (modules/nixos/tailscale.nix).
Singleton {
  id: root
  property int state: -1 // ipn.State: 4 stopped, 5 starting, 6 running; -1 no daemon
  readonly property bool available: state >= 0
  readonly property bool running: state === 6

  function toggle() {
    Quickshell.execDetached(["tailscale", running ? "down" : "up"])
  }

  Process {
    id: watch
    running: true
    command: ["tailscale", "debug", "watch-ipn", "--initial"]
    stdout: SplitParser {
      // Pretty-printed JSON: the backend state is the one top-level "State".
      onRead: line => {
        const m = /^\t"State": (\d+)/.exec(line)
        if (m) root.state = Number(m[1])
      }
    }
    // tailscaled restarted or is missing: try again shortly.
    onExited: { root.state = -1; retry.start() }
  }

  Timer { id: retry; interval: 10000; onTriggered: watch.running = true }
}
