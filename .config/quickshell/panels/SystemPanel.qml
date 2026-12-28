import QtQuick
import qs
import qs.components
import qs.services

Column {
    id: summary
    width: 480 - 2 * Theme.panelPadding

    PanelText { text: "System"; font.bold: true; height: 64; topPadding: 4 }

    component Reading: Item {
        required property string label
        required property string value
        width: summary.width
        height: Theme.panelRow
        PanelText { text: parent.label; color: Theme.secondary; anchors.verticalCenter: parent.verticalCenter }
        PanelText { text: parent.value; anchors.right: parent.right; anchors.verticalCenter: parent.verticalCenter }
    }

    Reading { label: "CPU"; value: SystemStats.cpu + "%" }
    Reading { label: "Memory"; value: SystemStats.ram + "%" }
    Reading { label: "Swap"; value: SystemStats.swap + "%" }
    Reading {
        label: "Temperature"
        value: SystemStats.snapshot.temp == null ? "—" : SystemStats.temperature + " °C"
    }
}
