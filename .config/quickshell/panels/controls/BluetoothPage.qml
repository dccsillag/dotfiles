pragma ComponentBehavior: Bound
import QtQuick
import Quickshell.Bluetooth
import qs
import qs.components
import qs.services

Item {
    id: page
    required property BluetoothInfo info
    required property bool showCursor

    // A lost selection must not turn the next Enter into a radio toggle.
    property bool radioSelected: false
    property BluetoothDevice selected: null
    property bool pendingG: false
    readonly property int index: info.devices.indexOf(selected)
    property bool waitingForRows: false
    onShowCursorChanged: {
        pendingG = false
        waitingForRows = false
        radioSelected = false
        selected = null
        if (showCursor) list.positionViewAtBeginning()
    }
    onIndexChanged: if (index >= 0) Qt.callLater(reveal)

    function reveal() {
        if (index >= 0) list.positionViewAtIndex(index, ListView.Contain)
    }
    function select(i) {
        const position = Math.min(i, info.devices.length - 1)
        waitingForRows = !info.devices.length
        radioSelected = position < 0
        selected = radioSelected ? null : info.devices[position]
        if (radioSelected) list.positionViewAtBeginning()
        else reveal()
    }
    function activate() {
        if (radioSelected) {
            waitingForRows = !info.powered
            info.toggleRadio()
        }
        else if (index >= 0) info.toggle(selected)
    }
    function handleKey(event) {
        const secondG = pendingG
        pendingG = false
        if (event.key === Qt.Key_Down || event.text === "j") select(index + 1)
        else if (event.key === Qt.Key_Up || event.text === "k") select(index < 0 && !radioSelected ? 0 : index - 1)
        else if (event.text === "g") {
            if (secondG) select(0)
            else pendingG = true
        } else if (event.text === "G") select(info.devices.length - 1)
        else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter || event.key === Qt.Key_Space) {
            if (!event.isAutoRepeat) activate()
        } else return false
        return true
    }

    ControlHeader {
        id: radio
        hasSwitch: true
        title: "Bluetooth"
        summary: page.info.adapter ? page.info.adapter.adapterId + " · " + page.info.summary : page.info.summary
        selected: page.showCursor && page.radioSelected
        canSwitch: page.info.canSwitch
        powered: page.info.powered
        onToggled: { page.select(-1); page.activate() }
    }
    ControlList {
        id: list
        y: radio.height; width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? 42 : 0))
        model: page.info.devices
        emptyIcon: page.info.powered ? "󰂯" : "󰂲"
        emptyTitle: !page.info.adapter ? "Bluetooth unavailable"
            : page.info.blocked ? "Bluetooth is blocked"
            : page.info.changing ? page.info.summary
            : !page.info.powered ? "Bluetooth is off" : "No paired devices"
        emptyDetail: !page.info.adapter ? "Check the Bluetooth adapter and the BlueZ service."
            : page.info.blocked ? "Unblock the radio before turning it on."
            : !page.info.changing && !page.info.powered ? "Turn on Bluetooth to see paired devices." : ""
        onModelChanged: {
            if (page.showCursor && page.waitingForRows && page.info.devices.length) page.select(0)
            Qt.callLater(page.reveal)
        }
        onMovementEnded: {
            const row = itemAtIndex(page.index)
            if (!row || row.y + row.height <= contentY || row.y + row.header >= contentY + height)
                page.selected = null
        }
        delegate: ControlDeviceRow {
            required property BluetoothDevice modelData
            width: list.rowWidth
            heading: !index || index === page.info.connectedCount ? (connected ? "Connected" : "Paired") : ""
            connected: !!modelData?.connected
            available: page.info.canToggle(modelData)
            selected: page.showCursor && page.selected === modelData
            icon: page.info.deviceIcon(modelData)
            title: page.info.label(modelData)
            metricColor: modelData?.batteryAvailable && modelData.battery < 0.2 ? Theme.medium : Theme.secondary
            metric: connected && modelData?.batteryAvailable ? Math.round(modelData.battery * 100) + "%" : ""
            readonly property bool connecting: modelData?.state === BluetoothDeviceState.Connecting
            readonly property bool disconnecting: modelData?.state === BluetoothDeviceState.Disconnecting
            pending: connecting || disconnecting || !!modelData?.pairing
            action: !modelData ? "" : connecting ? "Connecting…" : disconnecting ? "Disconnecting…"
                : modelData.pairing ? "Pairing…" : connected ? "Disconnect" : modelData.blocked ? "Blocked" : "Connect"
            onActivated: { page.select(index); page.activate() }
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
