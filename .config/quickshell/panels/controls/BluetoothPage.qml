pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import Quickshell.Bluetooth
import qs
import qs.components
import qs.services

Item {
    id: page
    required property BluetoothInfo info
    required property bool showCursor
    signal interacted()

    // A lost selection must not turn the next Enter into a radio toggle.
    property bool radioSelected: true
    property BluetoothDevice selected: null
    property bool pendingG: false
    readonly property int index: info.devices.indexOf(selected)
    onShowCursorChanged: pendingG = false
    onIndexChanged: if (index >= 0) Qt.callLater(reveal)

    function reveal() {
        if (index >= 0) list.positionViewAtIndex(index, ListView.Contain)
    }
    function select(i) {
        const position = Math.min(i, info.devices.length - 1)
        radioSelected = position < 0
        selected = radioSelected ? null : info.devices[position]
        if (radioSelected) list.positionViewAtBeginning()
        else reveal()
    }
    function activate() {
        if (radioSelected) info.toggleRadio()
        else if (index >= 0) info.toggle(selected)
    }
    function handleKey(event) {
        const secondG = pendingG
        pendingG = false
        if (event.key === Qt.Key_Down || event.text === "j") select(index + 1)
        else if (event.key === Qt.Key_Up || event.text === "k") select(index - 1)
        else if (event.text === "g") {
            if (secondG) select(-1)
            else pendingG = true
        } else if (event.text === "G") select(info.devices.length - 1)
        else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter || event.key === Qt.Key_Space) {
            if (!event.isAutoRepeat) activate()
        } else return false
        return true
    }

    Rectangle {
        id: radio
        width: parent.width; height: 76
        radius: Theme.innerRadius
        color: page.showCursor && page.radioSelected ? Qt.alpha(Theme.accent, 0.14)
               : powerHover.hovered ? Theme.lightCenter : "transparent"
        Column {
            x: 16; width: parent.width - 110; spacing: 4
            anchors.verticalCenter: parent.verticalCenter
            PanelText { text: "Bluetooth"; font.bold: true; font.pixelSize: 18 }
            PanelText {
                width: parent.width
                color: Theme.secondary
                font.pixelSize: Theme.small
                text: page.info.adapter ? page.info.adapter.adapterId + " · " + page.info.summary : page.info.summary
            }
        }
        Rectangle {
            anchors.right: parent.right; anchors.rightMargin: 18
            anchors.verticalCenter: parent.verticalCenter
            width: 44; height: 24; radius: 12
            opacity: page.info.canSwitch ? 1 : 0.45
            color: page.info.powered ? Theme.accent : Theme.separator
            Rectangle {
                x: page.info.powered ? 23 : 3; y: 3
                width: 18; height: 18; radius: 9
                color: page.info.powered ? Theme.accentText : Theme.text
                Behavior on x { NumberAnimation { duration: Motion.hover } }
            }
        }
        HoverHandler { id: powerHover; enabled: page.info.canSwitch; cursorShape: Qt.PointingHandCursor }
        TapHandler {
            enabled: page.info.canSwitch
            onTapped: { page.interacted(); page.select(-1); page.activate() }
        }
    }
    Rectangle { y: radio.height + 20; width: parent.width; height: 1; color: Theme.separator }
    PanelText {
        x: 16; y: list.y + 14; width: parent.width - 32
        visible: !list.count
        color: Theme.secondary
        wrapMode: Text.WordWrap
        text: !page.info.adapter ? "Check that BlueZ is running and a Bluetooth adapter is available."
            : page.info.blocked ? "Unblock the Bluetooth radio before turning it on."
            : page.info.changing ? page.info.summary
            : !page.info.powered ? "Turn on Bluetooth to see paired devices."
            : "No paired devices on this adapter."
    }
    ListView {
        id: list
        y: radio.height + 36; width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? 42 : 0))
        model: page.info.devices
        clip: true
        boundsBehavior: Flickable.StopAtBounds
        ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
        onModelChanged: Qt.callLater(page.reveal)
        onMovementEnded: {
            const row = itemAtIndex(page.index)
            if (!row || row.y + row.height <= contentY || row.y + row.header >= contentY + height)
                page.selected = null
        }
        delegate: Item {
            id: entry
            required property int index
            required property BluetoothDevice modelData
            readonly property int header: !index ? 42 : index === page.info.connectedCount ? 58 : 0
            readonly property bool connected: !!modelData?.connected
            readonly property bool available: page.info.canToggle(modelData)
            width: list.width - (list.contentHeight > list.height ? 14 : 0)
            height: header + 66
            PanelText {
                visible: entry.header > 0
                x: 16; y: entry.header - 38; height: 28
                text: entry.connected ? "Connected" : "Paired"
                font.bold: true
            }
            Rectangle {
                y: entry.header; width: entry.width; height: 60
                radius: Theme.innerRadius
                color: page.showCursor && page.selected === entry.modelData ? Qt.alpha(Theme.accent, 0.14)
                       : hover.hovered ? Theme.lightCenter : "transparent"
                PanelText {
                    width: 54; height: parent.height
                    horizontalAlignment: Text.AlignHCenter
                    font.family: Theme.icons; font.pixelSize: 21
                    color: entry.connected ? Theme.accent : Theme.secondary
                    text: page.info.deviceIcon(entry.modelData)
                }
                PanelText {
                    x: 56; width: battery.x - x - 10; height: parent.height
                    text: page.info.label(entry.modelData)
                    wrapMode: Text.WrapAtWordBoundaryOrAnywhere
                    maximumLineCount: 2
                }
                PanelText {
                    id: battery
                    anchors.right: action.left; anchors.rightMargin: 12
                    height: parent.height
                    font.pixelSize: Theme.small
                    color: entry.modelData?.batteryAvailable && entry.modelData.battery < 0.2 ? Theme.medium : Theme.secondary
                    text: entry.connected && entry.modelData?.batteryAvailable
                        ? Math.round(entry.modelData.battery * 100) + "%" : ""
                }
                PanelText {
                    id: action
                    anchors.right: parent.right; anchors.rightMargin: 16
                    width: 116; height: parent.height
                    horizontalAlignment: Text.AlignRight
                    color: !entry.available ? Theme.inactive : hover.hovered ? Theme.accent : Theme.secondary
                    text: {
                        const device = entry.modelData
                        if (!device) return ""
                        if (device.state === BluetoothDeviceState.Connecting) return "Connecting…"
                        if (device.state === BluetoothDeviceState.Disconnecting) return "Disconnecting…"
                        if (device.pairing) return "Pairing…"
                        return entry.connected ? "Disconnect" : device.blocked ? "Blocked" : "Connect"
                    }
                }
                HoverHandler { id: hover; enabled: entry.available; cursorShape: Qt.PointingHandCursor }
                TapHandler {
                    enabled: entry.available
                    onTapped: { page.interacted(); page.select(entry.index); page.activate() }
                }
            }
        }
    }
    PanelText {
        id: errorText
        visible: !!text
        anchors.bottom: parent.bottom
        x: 16; width: parent.width - 32; height: 38
        color: Theme.medium
        text: page.info.failure
    }
}
