pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import Quickshell.Services.Pipewire
import qs
import qs.components
import qs.services

Item {
    id: page
    required property AudioState info
    required property bool showCursor

    // Device controls follow the system defaults. Mixer and picker selections
    // follow node objects, never row numbers (even if PipeWire reuses an ID).
    property int section: 0 // output, input, applications
    property PwNode stream: null
    property bool picking: false
    property PwNode candidate: null
    property bool movedInPicker: false
    property bool pendingG: false
    property bool showHelp: false
    readonly property var devices: section === 1 ? info.inputs : info.outputs
    readonly property PwNode currentDevice: section === 1 ? info.input : info.output
    readonly property int streamIndex: info.streams.indexOf(stream)
    readonly property int candidateIndex: devices.indexOf(candidate)
    readonly property PwNode target: section !== 2 ? currentDevice : streamIndex >= 0 ? stream : null
    onShowCursorChanged: {
        if (showCursor) select(0)
        else { picking = false; pendingG = false; showHelp = false }
    }

    // Follow external changes until the user explicitly moves the cursor.
    onCurrentDeviceChanged: {
        if (picking && currentDevice && (!movedInPicker || !candidate)) candidate = currentDevice
    }
    function reveal() {
        if (picking && candidateIndex >= 0) choices.positionViewAtIndex(candidateIndex, ListView.Contain)
        else if (!picking && section === 2 && streamIndex >= 0)
            mixer.positionViewAtIndex(streamIndex, ListView.Contain)
    }
    function select(index) {
        if (picking) {
            movedInPicker = true
            candidate = devices[Math.max(0, Math.min(index, devices.length - 1))] ?? null
        } else {
            const next = Math.max(0, Math.min(index, info.streams.length + 1))
            section = Math.min(next, 2)
            stream = info.streams[next - 2] ?? null
        }
        reveal()
    }
    function openPicker() {
        movedInPicker = false
        candidate = currentDevice ?? devices[0] ?? null
        picking = true
        Qt.callLater(reveal)
    }
    function choose(node) {
        if (!node) return
        info.choose(node, section === 1)
        picking = false
    }
    function handleKey(event) {
        const key = event.key
        const text = event.text
        const secondG = pendingG
        pendingG = false
        const index = picking ? candidateIndex : section < 2 ? section : streamIndex + 2
        if (text === "?") {
            if (!event.isAutoRepeat) {
                showHelp = !showHelp
                Qt.callLater(reveal)
            }
        } else if (key === Qt.Key_Escape && picking) picking = false
        else if (key === Qt.Key_Down || text === "j") select(index + 1)
        else if (key === Qt.Key_Up || text === "k")
            select(!picking && section === 2 && streamIndex < 0 ? 1 : index - 1)
        else if (text === "g") {
            if (secondG) select(0)
            else pendingG = true
        } else if (text === "G") select(picking ? devices.length - 1 : info.streams.length + 1)
        else if (key === Qt.Key_Return || key === Qt.Key_Enter) {
            if (event.isAutoRepeat) return true
            if (picking) choose(candidate)
            else if (section !== 2) openPicker()
        } else if (picking) return false
        else if (text === "m") {
            if (!event.isAutoRepeat) info.toggle(target)
        } else if (key === Qt.Key_Left || key === Qt.Key_Right || text === "h" || text === "l") {
            const audio = info.controls(target)
            const delta = key === Qt.Key_Left || text === "h" ? -5 : 5
            if (audio) info.setLevel(target, Math.round(audio.volume * 100) + delta)
        } else return false
        return true
    }

    NestedPane { id: overview; current: !page.picking }
    NestedPane { id: picker; current: page.picking; nested: true }
    ControlHeader {
        id: header
        parent: overview
        title: "Audio"
        summary: {
            if (page.info.changeMessage) return page.info.changeMessage
            if (!page.info.online) return "PipeWire unavailable"
            const outputs = page.info.outputs.length, inputs = page.info.inputs.length
            return outputs + (outputs === 1 ? " output" : " outputs") + " · "
                + inputs + (inputs === 1 ? " input" : " inputs")
        }
    }
    ControlHeader {
        id: pickerHeader
        parent: picker
        back: true
        title: page.section === 1 ? "Input devices" : "Output devices"
        summary: page.info.online ? page.devices.length + " available" : "PipeWire unavailable"
        onBackRequested: page.picking = false
    }
    component Hint: Row {
        id: hint
        required property string binding
        required property string description
        spacing: 7
        Rectangle {
            width: keyLabel.implicitWidth + 14; height: 24
            radius: 5
            color: Qt.alpha(Theme.text, 0.065)
            PanelText {
                id: keyLabel
                anchors.centerIn: parent
                text: hint.binding
                font.family: "monospace"
                font.pixelSize: Theme.small
            }
        }
        PanelText { height: 24; text: hint.description; font.pixelSize: Theme.small; color: Theme.secondary }
    }
    Row {
        id: hints
        anchors.bottom: parent.bottom
        anchors.bottomMargin: 4
        anchors.horizontalCenter: parent.horizontalCenter
        visible: page.showHelp
        spacing: 14
        Hint { binding: "j/k"; description: "Navigate" }
        Hint { binding: "h/l"; description: "Volume" }
        Hint { binding: "m"; description: "Toggle mute" }
        Hint { binding: "Enter"; description: "Device" }
        Hint { binding: "Esc"; description: "Back" }
    }
    Item {
        parent: overview
        anchors.fill: parent
        anchors.topMargin: header.height
        anchors.bottomMargin: page.showHelp ? 50 : 0
        Repeater {
            model: 2
            delegate: AudioRow {
                required property int index
                y: index * (height + 12)
                width: page.width
                deviceLabel: index ? "Input" : "Output"
                node: index ? page.info.input : page.info.output
                stateInfo: page.info
                selected: page.showCursor && page.section === index
                onInteracted: page.select(index)
                onPickDevice: page.openPicker()
            }
        }
        Rectangle { y: 240; width: parent.width; height: 1; color: Theme.separator }
        PanelText { x: 16; y: 260; text: "Applications"; font.bold: true; font.pixelSize: 18 }
        PanelText {
            x: 16; y: 304
            visible: !mixer.count
            color: Theme.secondary
            text: page.info.online ? "No playback streams" : "PipeWire unavailable"
        }
        ListView {
            id: mixer
            y: 296; width: parent.width; height: Math.max(0, parent.height - y)
            clip: true
            spacing: 8
            boundsBehavior: Flickable.StopAtBounds
            model: page.info.streams
            onModelChanged: Qt.callLater(page.reveal)
            onMovementEnded: {
                const row = itemAtIndex(page.streamIndex)
                if (!row || row.y + row.height <= contentY || row.y >= contentY + height)
                    page.stream = null
            }
            ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
            delegate: AudioRow {
                required property PwNode modelData
                width: mixer.width - (mixer.contentHeight > mixer.height ? 14 : 0)
                node: modelData
                stateInfo: page.info
                selected: page.showCursor && page.section === 2 && page.stream === node
                onInteracted: {
                    page.section = 2
                    page.stream = node
                }
            }
        }
    }
    Item {
        parent: picker
        anchors.fill: parent
        anchors.topMargin: pickerHeader.height
        anchors.bottomMargin: page.showHelp ? 50 : 0
        PanelText {
            x: 16; y: 16; visible: !choices.count
            text: page.info.online ? "No devices available" : "PipeWire unavailable"
            color: Theme.secondary
        }
        ListView {
            id: choices
            anchors.fill: parent
            clip: true
            model: page.devices
            onModelChanged: Qt.callLater(page.reveal)
            onMovementEnded: {
                const row = itemAtIndex(page.candidateIndex)
                if (!row || row.y + row.height <= contentY || row.y >= contentY + height)
                    page.candidate = null
            }
            spacing: 6
            boundsBehavior: Flickable.StopAtBounds
            ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
            delegate: Rectangle {
                id: option
                required property PwNode modelData
                width: choices.width - 14; height: 64
                radius: Theme.innerRadius
                readonly property bool isDefault: !!modelData && page.currentDevice?.id === modelData.id
                color: page.candidate === modelData ? Qt.alpha(Theme.accent, 0.16)
                       : hover.hovered ? Theme.lightCenter : "transparent"
                PanelText {
                    anchors.fill: parent
                    leftPadding: 14; rightPadding: 32
                    wrapMode: Text.WrapAtWordBoundaryOrAnywhere
                    maximumLineCount: 2
                    text: page.info.label(option.modelData)
                    color: option.isDefault ? Theme.accent : Theme.text
                }
                Rectangle {
                    anchors.verticalCenter: parent.verticalCenter
                    anchors.right: parent.right; anchors.rightMargin: 14
                    width: 6; height: 6; radius: 3
                    color: Theme.accent
                    visible: option.isDefault
                }
                HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
                TapHandler { onTapped: page.choose(option.modelData) }
            }
        }
    }
}
