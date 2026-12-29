pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import qs
import qs.components
import qs.services

Item {
    id: page
    required property WifiInfo info
    required property bool showCursor

    // A lost selection is not the radio: a vanished network must never make
    // the next Enter turn Wi-Fi off. SSIDs are nonempty in the visible list.
    property bool radioSelected: true
    property string selected: ""
    property bool pendingG: false
    readonly property int index: info.networks.findIndex(n => n.ssid === selected)
    property var request: null
    // Retain only the network label/metadata during the exit animation.
    property bool joining: false
    readonly property Item joinTarget: prompt.item?.keyTarget ?? null
    property bool waitingForRows: false
    // Start on an alternative as before, but k can now reach the active row.
    readonly property int firstNetwork: info.networks[0]?.active && info.networks.length > 1 ? 1 : 0
    onShowCursorChanged: {
        pendingG = false
        if (showCursor) select(firstNetwork)
        else joining = false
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
        else if (event.key === Qt.Key_Up || event.text === "k") select(index - 1)
        else if (event.text === "g") {
            if (secondG) select(-1)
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
        summary: page.info.available ? page.info.snapshot.iface + " · " + page.info.summary : page.info.summary
        selected: page.showCursor && page.radioSelected
        powered: page.info.powered
        canSwitch: page.info.available && !page.info.busy
        onToggled: { page.select(-1); page.toggleRadio() }
    }
    PanelText {
        parent: overview
        x: 16; y: radio.height + 16
        visible: !list.count
        color: Theme.secondary
        text: !page.info.available ? "Check the Wi-Fi adapter and NetworkManager service."
            : !page.info.powered ? "Turn on Wi-Fi to see available networks."
            : "No networks reported by NetworkManager."
    }
    ListView {
        id: list
        parent: overview
        y: radio.height; width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? 42 : 0))
        model: page.info.networks
        clip: true
        spacing: 6
        boundsBehavior: Flickable.StopAtBounds
        ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
        onModelChanged: {
            if (page.showCursor && page.waitingForRows && page.info.networks.length) page.select(page.firstNetwork)
            Qt.callLater(page.reveal)
        }
        onMovementEnded: {
            const row = itemAtIndex(page.index)
            if (!row || row.y + row.height <= contentY || row.y >= contentY + height) page.selected = ""
        }
        delegate: Rectangle {
            id: network
            required property int index
            required property var modelData
            readonly property bool known: page.info.profiles.has(modelData.ssid)
            readonly property bool connecting: page.info.pending === modelData.ssid
            readonly property bool actionable: !page.info.busy && (modelData.active ||
                (!page.info.loadingProfiles && (known || modelData.mode !== "unsupported")))
            width: list.width - (list.contentHeight > list.height ? 14 : 0)
            height: 64
            radius: Theme.innerRadius
            color: page.showCursor && page.selected === modelData.ssid ? Qt.alpha(Theme.accent, 0.14)
                   : hover.hovered ? Theme.lightCenter : "transparent"
            PanelText {
                width: 54; height: parent.height
                horizontalAlignment: Text.AlignHCenter
                font.family: Theme.icons; font.pixelSize: 21
                color: network.modelData.active ? Theme.accent : Theme.secondary
                text: network.modelData.signal >= 75 ? "󰤨" : network.modelData.signal >= 50 ? "󰤥"
                    : network.modelData.signal >= 25 ? "󰤢" : "󰤟"
            }
            Column {
                x: 56; width: strength.x - x - 12; spacing: 4
                anchors.verticalCenter: parent.verticalCenter
                PanelText {
                    width: parent.width
                    text: network.modelData.ssid
                    color: network.modelData.active ? Theme.accent : Theme.text
                }
                PanelText {
                    width: parent.width
                    font.pixelSize: Theme.small; color: Theme.secondary
                    text: (network.modelData.mode === "open" ? "Open" : network.modelData.security)
                          + (network.known ? "  (known)" : "")
                }
            }
            PanelText {
                id: strength
                anchors.right: action.left; anchors.rightMargin: 12
                height: parent.height
                font.pixelSize: Theme.small; color: Theme.secondary
                text: network.modelData.signal + "%"
            }
            PanelText {
                id: action
                anchors.right: parent.right; anchors.rightMargin: 16
                width: 134; height: parent.height
                horizontalAlignment: Text.AlignRight
                color: network.modelData.active || hover.hovered ? Theme.accent : network.actionable ? Theme.secondary : Theme.inactive
                text: network.connecting ? (page.info.disconnecting ? "Disconnecting…" : "Connecting…")
                    : network.modelData.active ? "Disconnect"
                    : page.info.loadingProfiles ? "Checking…"
                    : !network.known && network.modelData.mode === "unsupported" ? "Setup required" : "Connect"
                BusySpinner {
                    visible: network.connecting
                    anchors.verticalCenter: parent.verticalCenter
                    x: parent.width - parent.implicitWidth - width - 6
                }
            }
            HoverHandler { id: hover; enabled: network.actionable; cursorShape: Qt.PointingHandCursor }
            TapHandler {
                enabled: network.actionable
                onTapped: { page.select(network.index); page.activate(network.modelData) }
            }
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
