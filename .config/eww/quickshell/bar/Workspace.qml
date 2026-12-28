import QtQuick
import qs
import qs.services

Rectangle {
    implicitWidth: name.implicitWidth + 2 * Theme.groupPadding
    color: Theme.accent
    radius: Theme.innerRadius
    topRightRadius: Theme.radius - Theme.padding
    bottomRightRadius: topRightRadius

    BarText {
        id: name
        anchors.centerIn: parent
        color: Theme.accentText
    }

    Poll {
        interval: 200
        command: ["wmctrl", "-d"]
        onSample: output => {
            for (const line of output.split("\n")) {
                // WA is either "N/A" (XMonad) or an origin followed by dimensions.
                const match = line.match(/^\s*\d+\s+\*\s+.*?WA:\s+(?:N\/A|\S+\s+\d+x\d+)\s+(.+)$/)
                if (match) {
                    name.text = match[1].trim()
                    return
                }
            }
        }
    }
}
