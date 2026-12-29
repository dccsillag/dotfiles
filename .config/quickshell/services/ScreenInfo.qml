import QtQuick
import Quickshell.Io
import "Displays.js" as Displays

// Owned by the popup: no display or backlight polling when it is closed.
Item {
    id: info
    property var displays: []
    property string displayStatus: "Reading displays…"
    property string device: ""
    property int brightness: -1
    property string backlightStatus: ""
    readonly property string summary: {
        const n = displays.length
        const label = n ? n + (n === 1 ? " display" : " displays") : displayStatus
        return label + (device ? " · " + brightness + "%" : "")
    }

    Poll {
        interval: 5000
        command: ["bash", "-c", "LC_ALL=C xrandr --current --prop || echo unavailable"]
        onSample: output => {
            const next = Displays.connected(output)
            if (JSON.stringify(next) !== JSON.stringify(info.displays)) info.displays = next
            info.displayStatus = output.endsWith("unavailable") ? "Cannot query RandR" : "No displays connected"
        }
    }

    // Only target the backlight class, never keyboard LEDs or external displays.
    Poll {
        interval: 1500
        command: ["bash", "-c", "compgen -G '/sys/class/backlight/*' >/dev/null || exit 0; "
                  + "command -v brightnessctl >/dev/null || { echo missing; exit 0; }; "
                  + "brightnessctl -c backlight -m info || echo error"]
        onSample: output => {
            if (writer.running || flush.running) return
            const fields = output.split(",")
            const level = parseInt(fields[3], 10)
            if (fields[1] === "backlight" && level >= 0 && level <= 100) {
                info.device = fields[0]
                info.brightness = level
            } else {
                info.device = ""
                info.brightness = -1
                info.backlightStatus = output === "missing" ? "brightnessctl not installed"
                                     : output ? "Cannot read backlight" : ""
            }
        }
    }

    function setBrightness(percent) {
        if (!device) return
        brightness = Math.max(1, Math.min(100, Math.round(percent)))
        if (!flush.running) writeLevel()
    }
    // Coalesce drag events and never race two writes against each other.
    function writeLevel() {
        if (!writer.running) {
            writer.command = ["brightnessctl", "-c", "backlight", "-d", device, "set", brightness + "%"]
            writer.running = true
            flush.sent = brightness
        }
        flush.restart()
    }
    Timer {
        id: flush
        property int sent: -1
        interval: 50
        onTriggered: if (sent !== info.brightness) info.writeLevel()
    }
    Process {
        id: writer
        onExited: code => info.backlightStatus = code ? "Could not set brightness" : ""
    }
}
