pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import qs
import qs.components
import qs.services

Item {
    id: page
    required property ScreenInfo info
    required property bool showCursor
    signal interacted()

    function handleKey(event) {
        const key = event.key
        if (key === Qt.Key_Up || event.text === "k") list.decrementCurrentIndex()
        else if (key === Qt.Key_Down || event.text === "j") list.incrementCurrentIndex()
        else if (!info.device) return false
        else if (key === Qt.Key_Left || event.text === "h") info.setBrightness(info.brightness - 5)
        else if (key === Qt.Key_Right || event.text === "l") info.setBrightness(info.brightness + 5)
        else return false
        return true
    }

    PanelText { text: "Connected displays"; font.pixelSize: 18; font.bold: true; height: 44 }
    ListView {
        id: list
        y: 56
        width: parent.width
        height: Math.min(contentHeight, page.height - y - footer.height - 24)
        clip: true
        boundsBehavior: Flickable.StopAtBounds
        model: page.info.displays
        ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
        delegate: Item {
            id: display
            required property int index
            required property var modelData
            width: list.width - 12; height: 68
            PanelText {
                width: 46; height: parent.height
                horizontalAlignment: Text.AlignHCenter
                text: String(display.index + 1).padStart(2, "0")
                font.pixelSize: Theme.small
                color: Theme.accent
            }
            Column {
                x: 52; width: parent.width - x
                anchors.verticalCenter: parent.verticalCenter
                spacing: 5
                PanelText { width: parent.width; text: display.modelData.name || display.modelData.connector }
                PanelText {
                    visible: !!display.modelData.name
                    width: parent.width
                    text: display.modelData.connector
                    font.pixelSize: Theme.small
                    color: Theme.secondary
                }
            }
        }
    }
    PanelText {
        y: list.y; height: 44
        visible: !list.count
        text: page.info.displayStatus
        color: Theme.secondary
    }
    Item {
        id: footer
        y: Math.min(page.height - height, list.y + Math.max(68, list.height) + 24)
        width: parent.width
        height: visible ? 142 : 0
        visible: !!page.info.device || !!page.info.backlightStatus
        Rectangle { width: parent.width; height: 1; color: Theme.separator }
        PanelText { y: 24; text: "Brightness"; font.pixelSize: 18; font.bold: true }
        PanelText {
            y: 24; anchors.right: parent.right
            text: page.info.device ? page.info.brightness + "%" : ""
            color: Theme.secondary
        }
        Rectangle {
            y: 60; width: parent.width; height: 44
            visible: !!page.info.device
            radius: Theme.innerRadius
            color: page.showCursor ? Qt.alpha(Theme.accent, 0.16) : "transparent"
            ControlSlider {
                anchors.fill: parent
                anchors.margins: 4
                from: 1
                value: page.info.brightness
                selected: page.showCursor
                onMoved: {
                    page.interacted()
                    page.info.setBrightness(value)
                }
            }
        }
        PanelText {
            y: page.info.device ? 112 : 56
            text: page.info.backlightStatus
            color: Theme.secondary
        }
    }
}
