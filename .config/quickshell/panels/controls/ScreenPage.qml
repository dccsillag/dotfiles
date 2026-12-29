pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Item {
    id: page
    required property ScreenInfo info
    required property bool showCursor

    property bool selected: false
    property bool pendingG: false
    onShowCursorChanged: { selected = false; pendingG = false }

    function handleKey(event) {
        const key = event.key
        if (!info.device) return false
        const secondG = pendingG
        pendingG = false
        if (event.text === "g" && !secondG) { pendingG = true; return true }
        if (key === Qt.Key_Left || event.text === "h") info.setBrightness(info.brightness - 5)
        else if (key === Qt.Key_Right || event.text === "l") info.setBrightness(info.brightness + 5)
        else if (key !== Qt.Key_Up && key !== Qt.Key_Down && !["j", "k", "g", "G"].includes(event.text)) return false
        selected = true
        return true
    }

    ControlHeader {
        id: screenHeader
        title: "Screen"
        summary: page.info.displays.length === 1 ? "1 connected display" : page.info.displays.length + " connected displays"
    }
    ControlList {
        id: list
        y: screenHeader.height
        width: parent.width
        readonly property real availableHeight: page.height - y - footer.height - 16
        height: count ? Math.min(count * Theme.controlRow + (count - 1) * spacing, availableHeight) : availableHeight
        model: page.info.displays
        emptyIcon: "󰍹"
        emptyTitle: page.info.displayStatus
        delegate: ControlDeviceRow {
            required property var modelData
            width: list.rowWidth
            icon: /^(eDP|LVDS|DSI)/i.test(modelData.connector) ? "󰌢" : "󰍹"
            title: modelData.name || modelData.connector
            subtitle: modelData.name ? modelData.connector : ""
        }
    }
    Item {
        id: footer
        y: list.y + list.height + 16
        width: parent.width
        height: visible ? 142 : 0
        visible: !!page.info.device || !!page.info.backlightStatus
        Rectangle { width: parent.width; height: 1; color: Theme.separator }
        ControlSection { y: 8; text: "Brightness"; visible: !!page.info.device }
        ControlEmpty {
            anchors.fill: parent
            visible: !page.info.device
            icon: "󰃠"
            title: "Brightness unavailable"
            detail: page.info.backlightStatus
        }
        Rectangle {
            y: 48; width: list.rowWidth; height: 52
            visible: !!page.info.device
            radius: Theme.innerRadius
            color: page.selected ? Theme.controlSelection : "transparent"
            PanelText {
                width: Theme.controlIconWidth; height: parent.height
                horizontalAlignment: Text.AlignHCenter
                font.family: Theme.icons; font.pixelSize: 20
                text: "󰃠"
            }
            ControlSlider {
                anchors.verticalCenter: parent.verticalCenter
                x: Theme.controlIconWidth; width: level.x - x - 8
                from: 1
                value: page.info.brightness
                selected: page.selected
                onMoved: { page.selected = true; page.info.setBrightness(value) }
            }
            PanelText {
                id: level
                anchors.right: parent.right; anchors.rightMargin: 16
                horizontalAlignment: Text.AlignRight
                width: 54; height: parent.height
                text: page.info.brightness + "%"
            }
        }
        PanelText {
            visible: !!page.info.device
            x: 16; y: 112
            text: page.info.backlightStatus
            color: Theme.secondary
        }
    }
}
