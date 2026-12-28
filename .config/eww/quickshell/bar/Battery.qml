import QtQuick
import qs
import qs.services

Rectangle {
    id: battery
    readonly property bool low: SystemStats.capacity >= 0 && SystemStats.capacity < 20
    property color foreground: low ? Theme.emphasis : Theme.text
    readonly property string suffix: ({"Charging": "↑", "Discharging": "↓", "Not charging": " ",
                                        "Full": "✓"})[SystemStats.status] ?? "?"
    visible: SystemStats.capacity >= 0
    implicitWidth: contents.implicitWidth + 16
    radius: 6
    color: low ? Theme.critical : Qt.alpha(Theme.critical, 0)
    Behavior on color {
        ColorAnimation { duration: Motion.battery; easing.type: Motion.colorCurve }
    }
    Behavior on foreground {
        ColorAnimation { duration: Motion.battery; easing.type: Motion.colorCurve }
    }

    Row {
        id: contents
        anchors.centerIn: parent
        height: parent.height
        spacing: 4
        BarText {
            height: parent.height
            font.family: Theme.icons
            color: battery.foreground
            text: "󰂀"
        }
        BarText {
            height: parent.height
            color: battery.foreground
            text: SystemStats.capacity + "%" + battery.suffix
        }
    }
}
