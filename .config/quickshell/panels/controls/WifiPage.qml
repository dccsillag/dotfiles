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
    signal interacted()

    // A lost selection is not the radio: a vanished network must never make
    // the next Enter turn Wi-Fi off. SSIDs are nonempty in the visible list.
    property bool radioSelected: true
    property string selected: ""
    property bool pendingG: false
    readonly property int index: info.networks.findIndex(n => n.ssid === selected)
    property var request: null
    readonly property bool joining: request !== null
    readonly property Item joinTarget: prompt.item?.keyTarget ?? null
    onShowCursorChanged: {
        pendingG = false
        if (!showCursor) request = null
    }
    function activate(network) {
        if (!network || network.active || info.busy || info.loadingProfiles) return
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
            if (radioSelected) info.toggleRadio()
            else if (index >= 0) activate(info.networks[index])
        } else return false
        return true
    }

    Loader {
        id: prompt
        anchors.fill: parent
        active: page.joining
        sourceComponent: Component {
            WifiJoin {
                info: page.info
                request: page.request
                onBack: { page.request = null; Qt.callLater(page.reveal) }
            }
        }
    }
    RadioRow {
        id: radio
        visible: !page.joining
        width: parent.width
        title: "Wi-Fi"
        summary: page.info.available ? page.info.snapshot.iface + " · " + page.info.summary : page.info.summary
        selected: page.showCursor && page.radioSelected
        powered: page.info.powered
        canSwitch: page.info.available && !page.info.busy
        onToggled: { page.interacted(); page.select(-1); page.info.toggleRadio() }
    }
    Rectangle { visible: !page.joining; y: radio.height + 20; width: parent.width; height: 1; color: Theme.separator }
    PanelText {
        x: 16; y: radio.height + 52
        visible: !page.joining && !list.count
        color: Theme.secondary
        text: !page.info.available ? "Check the Wi-Fi adapter and NetworkManager service."
            : !page.info.powered ? "Turn on Wi-Fi to see available networks."
            : "No networks reported by NetworkManager."
    }
    ListView {
        id: list
        visible: !page.joining
        y: radio.height + 36; width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? 42 : 0))
        model: page.info.networks
        clip: true
        spacing: 6
        boundsBehavior: Flickable.StopAtBounds
        ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
        onModelChanged: Qt.callLater(page.reveal)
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
            readonly property bool canJoin: (known || modelData.mode !== "unsupported") && !modelData.active
                                            && !page.info.busy && !page.info.loadingProfiles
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
                color: network.modelData.active || hover.hovered ? Theme.accent : network.canJoin ? Theme.secondary : Theme.inactive
                text: network.connecting ? "Connecting…" : network.modelData.active ? "Connected"
                    : page.info.loadingProfiles ? "Checking…"
                    : !network.known && network.modelData.mode === "unsupported" ? "Setup required" : "Connect"
                BusySpinner {
                    visible: network.connecting
                    anchors.verticalCenter: parent.verticalCenter
                    x: parent.width - parent.implicitWidth - width - 6
                }
            }
            HoverHandler { id: hover; enabled: network.canJoin; cursorShape: Qt.PointingHandCursor }
            TapHandler {
                enabled: network.canJoin
                onTapped: { page.interacted(); page.select(network.index); page.activate(network.modelData) }
            }
        }
    }
    PanelText {
        id: errorText
        visible: !page.joining && !!text
        anchors.bottom: parent.bottom
        x: 16; width: parent.width - 32; height: 38
        color: Theme.medium
        text: page.info.failure
    }
}
