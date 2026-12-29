pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.services

Column {
    id: sidebar
    required property var pages
    required property string audioSummary
    required property BluetoothInfo bluetooth
    required property WifiInfo wifi
    required property string screenSummary
    required property int current
    required property bool showCursor
    signal chosen(int index)
    spacing: 8

    Repeater {
        model: sidebar.pages
        delegate: Item {
            id: entry
            required property int index
            required property var modelData
            readonly property bool active: sidebar.current === index
            readonly property bool action: !!modelData.action
            readonly property bool isBluetooth: modelData.title === "Bluetooth"
            readonly property bool dimmed: isBluetooth ? (!sidebar.bluetooth.adapter || sidebar.bluetooth.blocked)
                                           : modelData.title === "Wi-Fi" && !sidebar.wifi.available
            readonly property bool divider: action && !sidebar.pages[index - 1].action
            width: sidebar.width
            height: row.height + (divider ? Theme.panelPadding : 0)
            Rectangle {
                visible: entry.divider
                x: 12; y: (Theme.panelPadding - sidebar.spacing) / 2
                width: parent.width - 2 * x; height: 1
                color: Theme.separator
            }
            Rectangle {
                id: row
                anchors.bottom: parent.bottom
                width: parent.width
                height: entry.action ? 58 : 86
                radius: Theme.innerRadius
                color: entry.active && sidebar.showCursor ? Qt.alpha(Theme.accent, 0.16)
                       : hover.hovered ? Theme.lightCenter : "transparent"
                Behavior on color { ColorAnimation { duration: Motion.hover } }
                // Keep the current page marked when focus moves into its controls.
                Rectangle {
                    anchors.verticalCenter: parent.verticalCenter
                    width: 3; height: 24; radius: 1.5
                    color: Theme.accent
                    visible: entry.active && !sidebar.showCursor
                }
                PanelText {
                    width: 64; height: parent.height
                    horizontalAlignment: Text.AlignHCenter
                    font.family: Theme.icons
                    font.pixelSize: entry.action ? 18 : 23
                    text: entry.modelData.icon
                    color: entry.dimmed ? Theme.inactive : entry.active ? Theme.accent : Theme.secondary
                }
                Column {
                    x: 66; width: shortcut.x - x - 12
                    anchors.verticalCenter: parent.verticalCenter
                    spacing: 5
                    PanelText {
                        width: parent.width
                        text: entry.modelData.title
                        color: entry.dimmed ? Theme.secondary : entry.active ? Theme.accent : Theme.text
                        font.pixelSize: entry.action ? Theme.body : 18
                        font.bold: !entry.action
                    }
                    PanelText {
                        visible: !!text
                        width: parent.width
                        wrapMode: Text.WrapAtWordBoundaryOrAnywhere
                        maximumLineCount: 2
                        font.pixelSize: Theme.small
                        text: entry.modelData.title === "Audio" ? sidebar.audioSummary
                            : entry.modelData.title === "Wi-Fi" ? sidebar.wifi.summary
                            : entry.modelData.title === "Screen" ? sidebar.screenSummary : ""
                        color: Theme.secondary
                    }
                    Flow {
                        id: caption
                        // Keep the fixed-height sidebar row to two lines.
                        readonly property var devices: entry.isBluetooth ? sidebar.bluetooth.batteryDevices : []
                        visible: entry.isBluetooth
                        width: parent.width
                        spacing: 6
                        PanelText {
                            text: sidebar.bluetooth.summary
                            font.pixelSize: Theme.small
                            color: Theme.secondary
                        }
                        Repeater {
                            model: caption.devices.slice(0, 3)
                            delegate: Row {
                                id: battery
                                required property var modelData
                                spacing: 4
                                PanelText {
                                    font.family: Theme.icons
                                    font.pixelSize: Theme.small
                                    text: sidebar.bluetooth.deviceIcon(battery.modelData)
                                    color: Theme.secondary
                                }
                                PanelText {
                                    font.pixelSize: Theme.small
                                    text: Math.round(battery.modelData.battery * 100) + "%"
                                    color: battery.modelData.battery < 0.2 ? Theme.medium : Theme.secondary
                                }
                            }
                        }
                        PanelText {
                            visible: caption.devices.length > 3
                            text: "+" + (caption.devices.length - 3)
                            font.pixelSize: Theme.small
                            color: Theme.secondary
                        }
                    }
                }
                Rectangle {
                    id: shortcut
                    anchors.right: parent.right
                    anchors.rightMargin: 18
                    anchors.verticalCenter: parent.verticalCenter
                    width: 24; height: 24; radius: 5
                    color: Qt.alpha(entry.active ? Theme.accent : Theme.text, entry.active ? 0.12 : 0.055)
                    PanelText {
                        anchors.centerIn: parent
                        font.family: "monospace"
                        font.pixelSize: Theme.small
                        text: entry.modelData.key
                        color: entry.active ? Theme.accent : Theme.secondary
                    }
                }
                HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
                TapHandler { onTapped: sidebar.chosen(entry.index) }
            }
        }
    }
}
