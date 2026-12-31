pragma Singleton
import QtQuick
import QtCore as Core
import Quickshell
import Quickshell.Io

Singleton {
    id: light
    readonly property bool automatic: preferences.automatic
    readonly property int target: preferences.target
    readonly property bool busy: worker.running
    property string current: automatic ? "Updating…" : "Off"
    property string failure: ""

    Core.Settings {
        id: preferences
        location: "file://" + Quickshell.statePath("night-light.ini")
        property bool automatic: false
        property int target: 4200
    }

    function toggle() {
        if (!busy) apply(!automatic)
    }
    function setTarget(kelvin) {
        if (!automatic) return
        preferences.target = Math.max(2500, Math.min(6500, Math.round(kelvin / 100) * 100))
        debounce.restart()
    }
    function refresh() {
        if (automatic && !busy) apply(true)
    }
    function apply(turnOn) {
        debounce.stop()
        worker.turnOn = turnOn
        worker.sent = target
        worker.command = ["bash", Quickshell.shellPath("services/night-light.sh"),
                          turnOn ? String(target) : "off"]
        worker.running = true
    }

    // Keep updating even with the popup closed. Reapply after display changes.
    Timer { interval: 60000; running: light.automatic; repeat: true; onTriggered: light.refresh() }
    Timer { id: debounce; interval: 200; onTriggered: light.refresh() }
    Connections {
        target: Quickshell
        function onScreensChanged() { if (light.automatic) debounce.restart() }
    }
    Process {
        id: worker
        property bool turnOn: false
        property int sent: 0
        stdout: StdioCollector {
            onStreamFinished: {
                const result = text.trim()
                if (result.startsWith("OK ")) {
                    preferences.automatic = worker.turnOn
                    light.current = result.slice(3)
                    light.failure = ""
                } else {
                    light.failure = result || "Redshift unavailable"
                    light.current = light.automatic ? "Unavailable" : "Off"
                }
                if (light.automatic && worker.sent !== light.target) debounce.restart()
            }
        }
    }
}
