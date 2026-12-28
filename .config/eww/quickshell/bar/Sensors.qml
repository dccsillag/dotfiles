import QtQuick
import qs
import qs.services

Row {
    id: sensors
    // Eww gives all four icons the width of the widest glyph.
    readonly property real cell: Math.max(cpu.implicitWidth, ram.implicitWidth,
                                          swap.implicitWidth, temp.implicitWidth) + 2 * Theme.iconPadding
    component Sensor: BarText {
        required property real value
        required property int mediumAbove
        property int heavyAbove: 80
        width: sensors.cell
        height: sensors.height
        font.family: Theme.icons
        color: value > heavyAbove ? Theme.heavy : value > mediumAbove ? Theme.medium : Theme.neutral
        Behavior on color {
            ColorAnimation { duration: Motion.sensor; easing.type: Motion.colorCurve }
        }
    }

    Sensor { id: cpu; text: ""; value: SystemStats.cpu; mediumAbove: 30 }
    Sensor { id: ram; text: ""; value: SystemStats.ram; mediumAbove: 40 }
    Sensor { id: swap; text: ""; value: SystemStats.swap; mediumAbove: 40 }
    Sensor { id: temp; text: ""; value: SystemStats.temperature; mediumAbove: 65; heavyAbove: 75 }
}
