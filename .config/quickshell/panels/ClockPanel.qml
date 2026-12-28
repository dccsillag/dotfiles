pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import Quickshell.Io
import qs
import qs.components

Item {
    id: panel
    required property real availableWidth
    readonly property var locations: [
        { name: "Brazil", zone: "America/Sao_Paulo" },
        { name: "New York", zone: "America/New_York" },
        { name: "Los Angeles", zone: "America/Los_Angeles" },
        { name: "France", zone: "Europe/Paris" },
        { name: "China", zone: "Asia/Shanghai" },
        { name: "AoE*", zone: "Etc/GMT+12" } // Anywhere on Earth: UTC−12
    ]
    property var readings: []
    Keys.forwardTo: [calendar]

    Process {
        id: sample
        command: ["bash", Quickshell.shellPath("services/world-clock.sh")]
                 .concat(panel.locations.map(location => location.zone))
        running: true
        stdout: StdioCollector {
            onStreamFinished: {
                const lines = text.trim().split("\n")
                if (lines.length === 2 * panel.locations.length) panel.readings = lines
            }
        }
    }
    SystemClock {
        id: clock
        precision: SystemClock.Minutes
        onDateChanged: sample.running = true
    }

    // Leave room for the popup's padding and keep both joins inside the bar.
    implicitWidth: Math.min(content.implicitWidth, availableWidth - 2 * Theme.panelPadding)
    implicitHeight: Math.ceil(content.implicitHeight * content.scale)

    Row {
        id: content
        // DetailPanel already supplies horizontal padding and half a pad below.
        leftPadding: Theme.panelPadding / 2
        rightPadding: leftPadding
        topPadding: Theme.panelPadding
        bottomPadding: Theme.panelPadding / 2
        spacing: Theme.panelPadding * 1.5
        transformOrigin: Item.TopLeft
        scale: implicitWidth > 0 ? panel.implicitWidth / implicitWidth : 1

        Grid {
            columns: 3
            Repeater {
                model: panel.locations
                delegate: Item {
                    required property int index
                    required property var modelData
                    width: 236
                    height: calendar.implicitHeight / 2

                    TimezoneClock {
                        anchors.centerIn: parent
                        width: parent.width
                        location: parent.modelData.name
                        dateText: panel.readings[2 * parent.index] ?? ""
                        timeText: panel.readings[2 * parent.index + 1] ?? ""
                    }
                }
            }
        }
        Item {
            width: 1
            height: calendar.implicitHeight
            Rectangle {
                anchors.fill: parent
                anchors.topMargin: Theme.panelPadding
                anchors.bottomMargin: Theme.panelPadding
                color: Theme.separator
            }
        }
        PanelCalendar {
            id: calendar
            today: clock.date
        }
    }
}
