pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Item {
    id: form
    required property WifiInfo info
    required property var request
    signal back()
    readonly property bool secured: request?.mode === "personal"
    readonly property Item keyTarget: secured && !info.busy ? password : form
    readonly property bool canSubmit: !info.busy && !info.loadingProfiles && (!secured || password.length > 0)

    function submit() {
        if (!canSubmit) return
        const entered = password.text
        password.clear()
        info.submit(request, entered)
    }
    function handleKey(event) {
        if (event.key === Qt.Key_Escape) {
            if (!event.isAutoRepeat) back()
        } else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter) {
            if (!event.isAutoRepeat) submit()
        } else return false
        return true
    }
    Keys.onPressed: event => { event.accepted = handleKey(event) }
    Connections {
        target: form.info
        function onCreated() { form.back() }
    }

    Column {
        x: 16; y: 16
        width: parent.width - 32
        spacing: 24
        PanelText {
            text: "‹   Wi-Fi"
            color: Theme.secondary
            HoverHandler { cursorShape: Qt.PointingHandCursor }
            TapHandler { onTapped: form.back() }
        }
        Column {
            width: parent.width; spacing: 8
            PanelText {
                width: parent.width
                text: form.request?.ssid ?? ""
                font.pixelSize: 22; font.bold: true
                wrapMode: Text.WrapAnywhere
            }
            PanelText {
                width: parent.width
                text: form.request?.uuid ? "The saved connection failed. Re-enter the network password to retry."
                    : form.secured ? form.request.security + " · Enter the network password."
                    : "This network is open. Your Wi-Fi traffic won’t be encrypted."
                color: form.secured ? Theme.secondary : Theme.medium
                wrapMode: Text.WordWrap
            }
        }
        Rectangle {
            visible: form.secured
            width: parent.width; height: 50
            radius: Theme.innerRadius
            color: Qt.alpha(Theme.text, 0.05)
            border.color: form.info.busy ? Theme.separator : Theme.accent
            PanelText {
                x: 16; height: parent.height
                visible: !password.length
                text: "Password"
                color: Theme.inactive
            }
            TextInput {
                id: password
                anchors.fill: parent
                anchors.leftMargin: 14; anchors.rightMargin: 14
                verticalAlignment: TextInput.AlignVCenter
                font.family: Theme.family; font.pixelSize: Theme.body
                color: Theme.text
                selectionColor: Theme.accent; selectedTextColor: Theme.accentText
                clip: true
                echoMode: TextInput.Password
                passwordMaskDelay: 0
                inputMethodHints: Qt.ImhHiddenText | Qt.ImhSensitiveData | Qt.ImhNoPredictiveText
                activeFocusOnPress: false
                readOnly: form.info.busy
                cursorVisible: !readOnly
                Keys.onPressed: event => { event.accepted = form.handleKey(event) }
            }
        }
        PanelText {
            width: parent.width
            leftPadding: form.info.busy ? 30 : 0
            text: form.info.failure || (form.info.busy ? "Connecting…" : form.request?.uuid
                ? "NetworkManager will use the existing profile."
                : "NetworkManager will save this network for your user account.")
            BusySpinner { visible: form.info.busy; anchors.verticalCenter: parent.verticalCenter }
            color: form.info.failure ? Theme.medium : Theme.secondary
            font.pixelSize: Theme.small
            wrapMode: Text.WordWrap
        }
        Row {
            anchors.right: parent.right
            spacing: 12
            Rectangle {
                width: 104; height: 42; radius: Theme.innerRadius
                color: cancelHover.hovered ? Theme.lightCenter : "transparent"
                PanelText { anchors.centerIn: parent; text: form.info.busy ? "Back" : "Cancel" }
                HoverHandler { id: cancelHover; cursorShape: Qt.PointingHandCursor }
                TapHandler { onTapped: form.back() }
            }
            Rectangle {
                width: 124; height: 42; radius: Theme.innerRadius
                enabled: form.canSubmit
                opacity: enabled ? 1 : 0.45
                color: connectHover.hovered ? Qt.lighter(Theme.accent, 1.1) : Theme.accent
                PanelText { anchors.centerIn: parent; text: "Connect"; color: Theme.accentText; font.bold: true }
                HoverHandler { id: connectHover; cursorShape: Qt.PointingHandCursor }
                TapHandler { onTapped: form.submit() }
            }
        }
    }
}
