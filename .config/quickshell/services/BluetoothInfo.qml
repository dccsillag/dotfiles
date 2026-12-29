import QtQuick
import Quickshell.Bluetooth

// Like the audio tracker, this lives only while the control center is open.
Item {
    id: info
    readonly property BluetoothAdapter adapter: Bluetooth.defaultAdapter
    readonly property bool powered: !!adapter?.enabled
    readonly property bool blocked: adapter?.state === BluetoothAdapterState.Blocked
    readonly property bool changing: adapter?.state === BluetoothAdapterState.Enabling
                                  || adapter?.state === BluetoothAdapterState.Disabling
    readonly property bool canSwitch: !!adapter && !blocked && !changing
    readonly property var devices: {
        if (!adapter || !powered || blocked) return []
        return adapter.devices.values.filter(d => d && (d.paired || d.connected))
            .sort((a, b) => Number(b.connected) - Number(a.connected) || label(a).localeCompare(label(b)))
    }
    readonly property int connectedCount: devices.filter(d => d.connected).length
    readonly property var batteryDevices: devices.filter(d => d.connected && d.batteryAvailable)
    readonly property string summary: {
        if (!adapter) return unavailable
        if (blocked) return "Blocked by rfkill"
        if (changing) return adapter.state === BluetoothAdapterState.Enabling ? "Turning on…" : "Turning off…"
        if (!powered) return "Off"
        return connectedCount ? connectedCount + " connected" : "Not connected"
    }

    // The native API has no separate service-availability flag. Only probe
    // the system bus when there is no adapter, without starting BlueZ.
    property string unavailable: "No adapter available"
    Poll {
        running: !info.adapter
        interval: 5000
        command: ["bash", "-c", "command -v busctl >/dev/null && busctl --system call org.freedesktop.DBus "
                  + "/org/freedesktop/DBus org.freedesktop.DBus NameHasOwner s org.bluez"]
        onSample: output => info.unavailable = output === "b false" ? "BlueZ unavailable"
                                             : output === "b true" ? "No adapter detected" : "No adapter available"
    }

    function deviceIcon(device) {
        const icon = device?.icon ?? ""
        if (icon.includes("head")) return "󰋋"
        if (icon.includes("keyboard")) return "󰌌"
        if (icon.includes("mouse")) return "󰍽"
        if (icon.includes("phone")) return "󰏲"
        if (icon.includes("audio")) return "󰓃"
        return "󰂯"
    }
    function label(device) {
        return device?.name || device?.deviceName || device?.address || "Bluetooth device"
    }
    function busy(device) {
        return device?.state === BluetoothDeviceState.Connecting || device?.state === BluetoothDeviceState.Disconnecting
    }
    function canToggle(device) {
        return powered && canSwitch && !pending && devices.includes(device) && !busy(device)
            && !device.pairing && (device.connected || !device.blocked)
    }
    function toggleRadio() {
        if (!canSwitch) return
        clearRequest()
        adapter.enabled = !powered
    }

    // BlueZ can return to the original state after an unsuccessful request.
    // Watch the requested object rather than its position in the sorted list.
    property BluetoothDevice pending: null
    property bool wantConnected: false
    property string failure: ""
    function clearRequest(message = "") {
        timeout.stop()
        pending = null
        failure = message
    }
    function toggle(device) {
        if (!canToggle(device)) return
        failure = ""
        wantConnected = !device.connected
        pending = device
        timeout.restart()
        device.connected = wantConnected
    }
    onAdapterChanged: clearRequest()
    onPoweredChanged: clearRequest()
    Connections {
        target: info.pending
        function onStateChanged() {
            const device = info.pending
            if (!device || info.busy(device)) return
            const connected = device.state === BluetoothDeviceState.Connected
            info.clearRequest(connected === info.wantConnected ? ""
                : (info.wantConnected ? "Could not connect to " : "Could not disconnect from ") + info.label(device))
        }
    }
    Timer {
        id: timeout
        interval: 30000
        onTriggered: if (info.pending) info.clearRequest("Request timed out: " + info.label(info.pending))
    }
}
