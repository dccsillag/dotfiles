pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Item {
    id: page
    required property WifiInfo info
    required property bool showCursor

    // A lost selection is not the radio: a vanished network must never make
    // the next Enter turn Wi-Fi off. SSIDs are nonempty in the visible list.
    property bool radioSelected: false
    property string selected: ""
    property bool pendingG: false
    readonly property int index: info.networks.findIndex(n => n.ssid === selected)
    property var request: null
    // Retain only the network label/metadata during the exit animation.
    property bool joining: false
    readonly property Item joinTarget: prompt.item?.keyTarget ?? null
    property bool waitingForRows: false
    onShowCursorChanged: {
        pendingG = false
        waitingForRows = false
        radioSelected = false
        selected = ""
        joining = false
        if (showCursor) list.positionViewAtBeginning()
    }
    function activate(network) {
        if (!network || info.busy) return
        if (network.active) { info.leave(network.ssid); return }
        if (info.loadingProfiles) return
        if (info.profiles.has(network.ssid) && info.retrySsid !== network.ssid) {
            info.join(network.ssid)
        } else if (network.mode !== "unsupported") {
            info.failure = ""
            ask(network)
        }
    }
    function ask(network) {
        request = { ssid: network.ssid, security: network.security, mode: network.mode,
                    bssid: network.bssid, iface: info.snapshot.iface, uuid: info.profiles.get(network.ssid) }
        joining = true
    }
    Connections {
        target: page.info
        function onPasswordNeeded(ssid) {
            if (page.showCursor && page.selected === ssid && page.index >= 0 && !page.joining)
                page.ask(page.info.networks[page.index])
        }
    }
    function reveal() {
        if (index >= 0) list.positionViewAtIndex(index, ListView.Contain)
    }
    function select(i) {
        const position = Math.min(i, info.networks.length - 1)
        waitingForRows = !info.networks.length
        radioSelected = position < 0
        selected = radioSelected ? "" : info.networks[position].ssid
        if (radioSelected) list.positionViewAtBeginning()
        else reveal()
    }
    function handleKey(event) {
        const secondG = pendingG
        pendingG = false
        if (event.key === Qt.Key_Down || event.text === "j") select(index + 1)
        else if (event.key === Qt.Key_Up || event.text === "k") select(index < 0 && !radioSelected ? 0 : index - 1)
        else if (event.text === "g") {
            if (secondG) select(0)
            else pendingG = true
        } else if (event.text === "G") select(info.networks.length - 1)
        else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter || event.key === Qt.Key_Space) {
            if (event.isAutoRepeat) return true
            if (radioSelected) toggleRadio()
            else if (index >= 0) activate(info.networks[index])
        } else return false
        return true
    }

    function toggleRadio() {
        waitingForRows = !info.powered
        info.toggleRadio()
    }

    NestedPane { id: overview; current: !page.joining }
    NestedPane {
        id: detail
        current: page.joining
        nested: true
        Loader {
            id: prompt
            anchors.fill: parent
            active: detail.current || detail.opacity > 0
            sourceComponent: Component {
                WifiJoin {
                    info: page.info
                    request: page.request
                    onBack: { page.joining = false; Qt.callLater(page.reveal) }
                }
            }
        }
    }
    ControlHeader {
        id: radio
        parent: overview
        hasSwitch: true
        title: "Wi-Fi"
        BusySpinner {
            anchors.right: parent.right
            anchors.rightMargin: 76
            y: 24
            visible: page.info.scanning
        }
        summary: page.info.available ? page.info.snapshot.iface + " · " + page.info.summary : page.info.summary
        selected: page.showCursor && page.radioSelected
        powered: page.info.powered
        canSwitch: page.info.available && !page.info.busy
        onToggled: { page.select(-1); page.toggleRadio() }
    }
    ControlList {
        id: list
        parent: overview
        y: radio.height; width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? 42 : 0))
        model: page.info.networks
        emptyIcon: page.info.powered ? "󰤨" : "󰤭"
        emptyTitle: !page.info.available ? "Wi-Fi unavailable"
            : !page.info.powered ? "Wi-Fi is off"
            : page.info.scanning ? "Scanning for networks…"
            : page.info.scanFailed ? "Could not scan for networks" : "No networks found"
        emptyDetail: !page.info.available ? "Check the Wi-Fi adapter and NetworkManager service."
            : !page.info.powered ? "Turn on Wi-Fi to see available networks." : ""
        onModelChanged: {
            if (page.showCursor && page.waitingForRows && page.info.networks.length) page.select(0)
            Qt.callLater(page.reveal)
        }
        onMovementEnded: {
            const row = itemAtIndex(page.index)
            if (!row || row.y + row.height <= contentY || row.y + row.header >= contentY + height) page.selected = ""
        }
        delegate: ControlDeviceRow {
            required property var modelData
            readonly property bool known: page.info.profiles.has(modelData.ssid)
            width: list.rowWidth
            heading: connected ? "Connected" : !index || page.info.networks[index - 1]?.active ? "Available" : ""
            connected: modelData.active
            selected: page.showCursor && page.selected === modelData.ssid
            pending: page.info.pending === modelData.ssid
            available: !page.info.busy && (modelData.active ||
                (!page.info.loadingProfiles && (known || modelData.mode !== "unsupported")))
            icon: modelData.signal >= 75 ? "󰤨" : modelData.signal >= 50 ? "󰤥"
                : modelData.signal >= 25 ? "󰤢" : "󰤟"
            title: modelData.ssid
            subtitle: (modelData.mode === "open" ? "Open" : modelData.security) + (known ? "  (known)" : "")
            metric: modelData.signal + "%"
            action: pending ? (page.info.disconnecting ? "Disconnecting…" : "Connecting…")
                : connected ? "Disconnect" : page.info.loadingProfiles ? "Checking…"
                : !known && modelData.mode === "unsupported" ? "Setup required" : "Connect"
            onActivated: { page.select(index); page.activate(modelData) }
        }
    }
    PanelText {
        id: errorText
        parent: overview
        visible: !!text
        anchors.bottom: parent.bottom
        x: 16; width: parent.width - 32; height: 38
        color: Theme.medium
        text: page.info.failure
    }
}
