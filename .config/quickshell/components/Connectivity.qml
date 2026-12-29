pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import qs.services

Column {
    id: network
    spacing: 2
    property var fields: []
    readonly property bool connected: !!fields[1]

    Poll {
        interval: 5000
        command: ["bash", Quickshell.shellPath("services/connectivity.sh")]
        onSample: output => {
            const lines = output.split("\n")
            network.fields = lines.length === 4 ? lines : []
        }
    }

    DetailReading { heading: true; label: "Connectivity"; value: network.fields[0] ?? "—" }
    DetailReading {
        label: "Connection"
        visible: network.connected
        note: network.fields[2] ? "(" + network.fields[2] + ")" : ""
        value: network.fields[1] || "—"
    }
    DetailReading { label: "Local IPv4"; visible: network.connected; value: network.fields[3] || "—" }
}
