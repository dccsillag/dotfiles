pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Effects
import Quickshell
import Quickshell.Services.Pipewire
import qs
import qs.components
import qs.services

Rectangle {
    id: row
    required property AudioState stateInfo
    required property PwNode node
    required property bool selected
    property string deviceLabel: ""
    readonly property bool device: !!deviceLabel
    readonly property var audio: stateInfo.controls(node)
    readonly property bool muted: !!audio?.muted
    signal interacted()
    signal pickDevice()

    height: device ? 112 : 78
    color: selected ? (muted ? Qt.alpha(Theme.text, 0.14) : Theme.controlSelection)
                    : hover.hovered ? Theme.lightCenter : "transparent"
    radius: Theme.innerRadius
    HoverHandler { id: hover }

    // Only the device selector opens a picker. The second line has the same
    // control positions on every row, including muted streams.
    PanelText {
        id: heading
        visible: row.device
        x: 16; y: 12; height: 50
        text: row.deviceLabel
        font.pixelSize: 18
        font.bold: true
        color: row.muted ? Theme.inactive : Theme.text
    }
    Rectangle {
        visible: row.device
        x: 100; y: heading.y; height: heading.height
        width: parent.width - x - 16
        radius: Theme.innerRadius
        color: Qt.alpha(Theme.text, pickerHover.hovered ? 0.10 : 0.045)
        PanelText {
            anchors.fill: parent
            leftPadding: 14; rightPadding: 38
            text: row.stateInfo.label(row.node)
            color: row.muted ? Theme.inactive : Theme.text
            wrapMode: Text.WrapAtWordBoundaryOrAnywhere
            maximumLineCount: 2
        }
        PanelText {
            anchors.right: parent.right
            width: 36; height: parent.height
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons
            text: ""
            color: row.muted ? Theme.inactive : pickerHover.hovered ? Theme.accent : Theme.secondary
        }
        HoverHandler { id: pickerHover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: { row.interacted(); row.pickDevice() } }
    }
    Item {
        visible: !row.device
        x: 16; y: 8; width: parent.width - 32; height: 24
        Image {
            id: icon
            visible: status === Image.Ready
            width: 20; height: 20
            anchors.verticalCenter: parent.verticalCenter
            sourceSize: Qt.size(20, 20)
            opacity: row.muted ? 0.6 : 1
            layer.enabled: row.muted && visible
            layer.effect: MultiEffect { saturation: -1 }
            source: {
                if (row.device || !row.node?.ready) return ""
                const props = row.node.properties
                const name = props["application.icon-name"] || props["application.process.binary"]
                return name ? Quickshell.iconPath(name, true) : ""
            }
        }
        PanelText {
            x: icon.visible ? 30 : 0
            width: Math.max(0, parent.width - x - destination.paintedWidth - 16)
            height: parent.height
            text: row.stateInfo.label(row.node)
            color: row.muted ? Theme.inactive : Theme.text
            font.bold: true
        }
        PanelText {
            id: destination
            readonly property string outputName: row.stateInfo.outputLabel(row.node)
            // Keep a real layout width even while the page or delegate is hidden.
            anchors.right: parent.right
            width: parent.width * 0.6
            horizontalAlignment: Text.AlignRight
            height: parent.height
            text: outputName ? "→  " + outputName : ""
            font.pixelSize: Theme.small
            color: row.muted ? Theme.inactive : Theme.secondary
        }
        TapHandler { onTapped: row.interacted() }
    }
    Rectangle {
        id: mute
        x: 8; y: slider.y; width: 40; height: slider.height
        radius: Theme.innerRadius
        enabled: !!row.audio
        color: muteHover.hovered ? Qt.alpha(Theme.text, 0.1) : "transparent"
        PanelText {
            anchors.centerIn: parent
            font.family: Theme.icons
            font.pixelSize: 20
            text: row.deviceLabel === "Input" ? (row.muted ? "󰍭" : "󰍬") : (row.muted ? "󰖁" : "󰕾")
            color: row.muted || !enabled ? Theme.inactive : muteHover.hovered ? Theme.accent : Theme.text
        }
        HoverHandler { id: muteHover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: { row.interacted(); row.stateInfo.toggle(row.node) } }
    }
    ControlSlider {
        id: slider
        x: Theme.controlIconWidth - leftPadding; width: level.x - x - 8
        y: parent.height - height - (row.device ? 9 : 7)
        enabled: !!row.audio
        selected: row.selected
        fillColor: row.muted ? Theme.inactive : Theme.accent
        opacity: !enabled ? 0.2 : row.muted ? 0.55 : 1
        value: (row.audio?.volume ?? 0) * 100
        onMoved: {
            row.interacted()
            row.stateInfo.setLevel(row.node, value)
        }
    }
    Column {
        id: level
        anchors.right: parent.right
        anchors.rightMargin: 16
        anchors.verticalCenter: slider.verticalCenter
        width: 54
        PanelText {
            visible: row.muted
            width: parent.width
            horizontalAlignment: Text.AlignRight
            text: "Muted"
            color: Theme.secondary
            font.bold: true
            font.pixelSize: Theme.small
        }
        PanelText {
            width: parent.width
            horizontalAlignment: Text.AlignRight
            text: row.audio ? Math.round(row.audio.volume * 100) + "%" : "—"
            font.pixelSize: row.muted ? Theme.small : Theme.body
            color: row.muted ? Theme.inactive : Theme.text
        }
    }
}
