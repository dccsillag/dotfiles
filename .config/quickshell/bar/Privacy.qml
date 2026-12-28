import QtQuick
import qs
import qs.services

Row {
    id: privacy
    required property real gap

    component Indicator: RevealText {
        property alias text: icon.text
        property alias color: icon.color
        height: privacy.height
        BarIcon {
            id: icon
            height: parent.height
            // Reveal the gap with the icon; leave no trailing space to center.
            leftPadding: privacy.gap
            color: Theme.critical
        }
    }

    Indicator { id: mic; text: "" }
    Indicator { id: camera; text: "󰄀" }
    Indicator { id: vpn; text: "󰩠"; color: Theme.vpn }

    Poll {
        interval: 200
        command: ["env", "LC_ALL=C", "pactl", "get-source-mute", "@DEFAULT_SOURCE@"]
        onSample: output => mic.shown = output.includes("Mute: no")
    }
    Poll {
        interval: 2000
        command: ["sh", "-c", "lsof -t /dev/video* 2>/dev/null"]
        onSample: output => camera.shown = output.length > 0
    }
    Poll {
        interval: 2000
        command: ["nmcli"]
        onSample: output => vpn.shown = /^proton/m.test(output)
    }
}
