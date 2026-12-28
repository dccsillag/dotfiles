import QtQuick
import qs
import qs.services

Rectangle {
    id: battery
    readonly property bool low: SystemStats.capacity >= 0 && SystemStats.capacity < 20
    property color foreground: low ? Theme.emphasis : Theme.text
    readonly property string suffix: ({"Charging": "↑", "Discharging": "↓", "Not charging": "",
                                        "Full": "✓"})[SystemStats.status] ?? "?"
    visible: SystemStats.capacity >= 0
    readonly property int inset: 8
    implicitWidth: contents.implicitWidth - symbol.ink.x - endMetrics.trailing + 2 * inset
    radius: 6
    color: low ? Theme.critical : Qt.alpha(Theme.critical, 0)
    Behavior on color {
        ColorAnimation { duration: Motion.battery; easing.type: Motion.colorCurve }
    }
    Behavior on foreground {
        ColorAnimation { duration: Motion.battery; easing.type: Motion.colorCurve }
    }

    // Measure just the outer edges. Preserve the natural spacing inside the badge.
    TextMetrics {
        id: endMetrics
        readonly property BarText last: battery.suffix ? statusMark : percentage
        font: last.font
        text: last.text
        renderType: Text.NativeRendering
        readonly property real trailing: last.implicitWidth - tightBoundingRect.x - tightBoundingRect.width
    }

    Row {
        id: contents
        // The thin arrow shaft leaves more open space than the solid battery icon.
        readonly property int opticalOffset: battery.suffix === "↑" || battery.suffix === "↓" ? 1 : 0
        x: battery.inset - symbol.ink.x + opticalOffset
        height: parent.height
        BarIcon {
            id: symbol
            height: parent.height
            rightPadding: 4
            color: battery.foreground
            text: "󰂀"
        }
        BarText {
            id: percentage
            height: parent.height
            color: battery.foreground
            text: SystemStats.capacity + "%"
        }
        BarIcon {
            id: statusMark
            visible: text.length > 0
            height: parent.height
            font.family: Theme.family
            color: battery.foreground
            text: battery.suffix
        }
    }
}
