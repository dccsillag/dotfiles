pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Item {
    id: page
    required property ScreenInfo info
    required property bool showCursor

    // 0: brightness, 1: automatic switch, 2: night temperature.
    readonly property int first: info.device ? 0 : 1
    readonly property int last: NightLight.automatic ? 2 : 1
    property int cursor: -1
    property bool pendingG: false
    onShowCursorChanged: { cursor = -1; pendingG = false }
    onFirstChanged: if (cursor === 0 && first === 1) cursor = 1
    onLastChanged: if (cursor > last) cursor = last

    function handleKey(event) {
        const key = event.key
        const secondG = pendingG
        pendingG = false
        if (event.text === "g" && !secondG) { pendingG = true; return true }
        const row = cursor < 0 ? first : cursor
        if (event.text === "g") cursor = first
        else if (event.text === "G") cursor = last
        else if (key === Qt.Key_Down || event.text === "j") cursor = cursor < 0 ? first : Math.min(last, row + 1)
        else if (key === Qt.Key_Up || event.text === "k") cursor = Math.max(first, row - 1)
        else if (row === 1 && [Qt.Key_Space, Qt.Key_Return, Qt.Key_Enter].includes(key)) {
            cursor = row
            if (!event.isAutoRepeat) NightLight.toggle()
        } else {
            const left = key === Qt.Key_Left || event.text === "h"
            if (row === 1 || (!left && key !== Qt.Key_Right && event.text !== "l")) return false
            cursor = row
            if (row === 0) info.setBrightness(info.brightness + (left ? -5 : 5))
            else NightLight.setTarget(NightLight.target + (left ? -100 : 100))
        }
        return true
    }

    ControlHeader {
        id: screenHeader
        title: "Screen"
        summary: page.info.displays.length === 1 ? "1 connected display" : page.info.displays.length + " connected displays"
    }

    component LevelRow: Rectangle {
        id: row
        required property string icon
        required property string reading
        property string caption: ""
        property alias slider: control
        signal adjusted(real value)
        width: parent.width
        height: caption ? 72 : 52
        radius: Theme.innerRadius
        color: control.selected ? Theme.controlSelection : "transparent"
        opacity: enabled ? 1 : 0.45
        PanelText {
            visible: !!row.caption
            x: Theme.controlIconWidth; y: 8
            text: row.caption
        }
        PanelText {
            anchors.verticalCenter: row.caption ? row.verticalCenter : control.verticalCenter
            width: Theme.controlIconWidth
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons; font.pixelSize: 20
            text: row.icon
        }
        ControlSlider {
            id: control
            anchors.bottom: parent.bottom; anchors.bottomMargin: 9
            x: Theme.controlIconWidth - leftPadding
            width: level.x - x - 8
            onMoved: row.adjusted(value)
        }
        PanelText {
            id: level
            anchors.right: parent.right; anchors.rightMargin: 16
            anchors.verticalCenter: control.verticalCenter
            horizontalAlignment: Text.AlignRight
            font.features: { "tnum": 1 }
            width: 54
            text: row.reading
        }
    }

    Column {
        id: controls
        y: screenHeader.height
        width: parent.width - Theme.controlGutter
        spacing: 12
        Column {
            width: parent.width
            visible: !!page.info.device
            ControlSection { text: "Brightness" }
            LevelRow {
                icon: "󰃠"
                reading: page.info.brightness + "%"
                slider.from: 1
                slider.value: page.info.brightness
                slider.selected: page.showCursor && page.cursor === 0
                onAdjusted: value => { page.cursor = 0; page.info.setBrightness(value) }
            }
        }
        Column {
            width: parent.width
            ControlSection { text: "Redshift" }
            Item {
                width: parent.width; height: Theme.controlRow
                ControlDeviceRow {
                    index: 0
                    width: parent.width
                    icon: "󰖔"
                    title: "Automatic"
                    subtitle: "Current: " + NightLight.current
                    selected: page.showCursor && page.cursor === 1
                }
                ControlSwitch {
                    anchors.right: parent.right; anchors.rightMargin: 12
                    anchors.verticalCenter: parent.verticalCenter
                    powered: NightLight.automatic
                    selected: false // The row already shows keyboard selection.
                    enabled: !NightLight.busy
                    onToggled: { page.cursor = 1; NightLight.toggle() }
                }
            }
            LevelRow {
                enabled: NightLight.automatic
                icon: ""
                caption: "Night temperature"
                reading: NightLight.target + " K"
                slider.from: 2500; slider.to: 6500; slider.stepSize: 100
                slider.value: NightLight.target
                slider.selected: page.showCursor && page.cursor === 2
                onAdjusted: value => { page.cursor = 2; NightLight.setTarget(value) }
            }
        }
    }

    Rectangle {
        id: divider
        y: controls.y + controls.height + 16
        width: parent.width; height: 1; color: Theme.separator
    }
    ControlSection { id: displays; y: divider.y + 8; text: "Connected displays" }
    ControlList {
        id: list
        y: displays.y + displays.height
        width: parent.width
        height: Math.max(0, parent.height - y - (errorText.visible ? errorText.height + 4 : 0))
        model: page.info.displays
        emptyIcon: "󰍹"
        emptyTitle: page.info.displayStatus
        delegate: ControlDeviceRow {
            required property var modelData
            width: list.rowWidth
            readonly property bool builtIn: /^(eDP|LVDS|DSI)/i.test(modelData.connector)
            icon: builtIn ? "󰌢" : "󰍹"
            title: builtIn ? "Built-in display" : modelData.name || "External display"
            subtitle: modelData.connector
        }
    }
    PanelText {
        id: errorText
        visible: !!text
        anchors.bottom: parent.bottom
        x: 16; width: parent.width - 32
        height: Math.max(38, implicitHeight)
        color: Theme.medium
        wrapMode: Text.WordWrap
        text: [page.info.backlightStatus, NightLight.failure].filter(message => !!message).join("\n")
    }
}
