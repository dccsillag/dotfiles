import QtQuick
import qs
import qs.services

Rectangle {
    id: battery
    readonly property bool low: SystemStats.capacity < 20
    readonly property string suffix: ({"Charging": "↑", "Discharging": "↓", "Not charging": " ",
                                        "Full": "✓"})[SystemStats.status] ?? "?"
    visible: SystemStats.capacity >= 0
    implicitWidth: contents.implicitWidth + 16
    radius: 6
    color: low ? Theme.critical : "transparent"

    Row {
        id: contents
        anchors.centerIn: parent
        height: parent.height
        spacing: 4
        BarText {
            height: parent.height
            font.family: Theme.icons
            color: battery.low ? Theme.emphasis : Theme.text
            text: "󰂀"
        }
        BarText {
            height: parent.height
            color: battery.low ? Theme.emphasis : Theme.text
            text: SystemStats.capacity + "%" + battery.suffix
        }
    }
}
