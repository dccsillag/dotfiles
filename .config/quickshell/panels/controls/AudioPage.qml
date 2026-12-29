pragma ComponentBehavior: Bound
import QtQuick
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
    property int section: -1 // none, then output, input, applications
    property PwNode stream: null
    property bool picking: false
    property PwNode candidate: null
    property bool movedInPicker: false
    property bool pendingG: false
    readonly property var devices: section === 1 ? info.inputs : info.outputs
    readonly property PwNode currentDevice: section === 1 ? info.input : info.output
    readonly property int streamIndex: info.streams.indexOf(stream)
    readonly property int candidateIndex: devices.indexOf(candidate)
    readonly property PwNode target: section !== 2 ? currentDevice : streamIndex >= 0 ? stream : null
    onShowCursorChanged: {
        section = -1
        stream = null
        picking = false
        pendingG = false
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
        if (key === Qt.Key_Escape && picking) picking = false
        else if (!info.online) return false
        else if (key === Qt.Key_Down || text === "j") select(index + 1)
        else if (key === Qt.Key_Up || text === "k")
            select(!picking && section === 2 && streamIndex < 0 ? 1 : index - 1)
        else if (text === "g") {
            if (secondG) select(0)
            else pendingG = true
        } else if (text === "G") select(picking ? devices.length - 1 : info.streams.length + 1)
        else if (section < 0) return false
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
    ControlEmpty {
        parent: overview
        anchors.fill: parent
        anchors.topMargin: header.height
        visible: !page.info.online
        icon: "󰖁"
        title: "PipeWire unavailable"
        detail: "Check that the PipeWire service is running."
    }
    Item {
        parent: overview
        anchors.fill: parent
        anchors.topMargin: header.height
        visible: page.info.online
        Column {
            id: deviceRows
            width: parent.width - Theme.controlGutter
            spacing: 12
            Repeater {
                model: 2
                delegate: AudioRow {
                    required property int index
                    width: deviceRows.width
                    deviceLabel: index ? "Input" : "Output"
                    node: index ? page.info.input : page.info.output
                    stateInfo: page.info
                    selected: page.showCursor && page.section === index
                    onInteracted: page.select(index)
                    onPickDevice: page.openPicker()
                }
            }
        }
        Rectangle { id: divider; y: deviceRows.height + 16; width: parent.width; height: 1; color: Theme.separator }
        ControlSection { id: apps; y: divider.y + 8; text: "Applications" }
        ControlList {
            id: mixer
            y: apps.y + apps.height; width: parent.width; height: Math.max(0, parent.height - y)
            emptyIcon: "󰎆"
            emptyTitle: "No playback streams"
            emptyDetail: "Applications appear here when they play audio."
            model: page.info.streams
            onModelChanged: Qt.callLater(page.reveal)
            onMovementEnded: {
                const row = itemAtIndex(page.streamIndex)
                if (!row || row.y + row.height <= contentY || row.y >= contentY + height)
                    page.stream = null
            }
            delegate: AudioRow {
                required property PwNode modelData
                width: mixer.rowWidth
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
        ControlList {
            id: choices
            anchors.fill: parent
            emptyIcon: page.section === 1 ? "󰍭" : "󰖁"
            emptyTitle: page.info.online ? "No devices available" : "PipeWire unavailable"
            model: page.devices
            onModelChanged: Qt.callLater(page.reveal)
            onMovementEnded: {
                const row = itemAtIndex(page.candidateIndex)
                if (!row || row.y + row.height <= contentY || row.y >= contentY + height)
                    page.candidate = null
            }
            delegate: Rectangle {
                id: option
                required property PwNode modelData
                width: choices.rowWidth; height: Theme.controlRow
                radius: Theme.innerRadius
                readonly property bool isDefault: !!modelData && page.currentDevice?.id === modelData.id
                color: page.candidate === modelData ? Theme.controlSelection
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
