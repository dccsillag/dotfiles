pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import qs
import qs.services

ListView {
    id: list
    required property string page
    signal requested(string binding)
    readonly property int rowHeight: 38
    readonly property int pageSize: Math.max(1, Math.floor(height / rowHeight))
    readonly property int first: Math.max(0, Math.ceil((contentY - originY) / rowHeight))
    readonly property int last: Math.min(count - 1, Math.floor((contentY - originY + height) / rowHeight) - 1)
    property bool pendingG: false
    model: XMonad.pages[page] ?? []
    clip: true
    boundsBehavior: Flickable.StopAtBounds
    highlightMoveDuration: 0
    keyNavigationEnabled: false

    function reset() {
        pendingG = false
        currentIndex = count ? 0 : -1
        positionViewAtBeginning()
    }
    onModelChanged: Qt.callLater(reset)
    onMovementEnded: {
        // Never leave Enter pointing at an off-screen action after mouse scrolling.
        if (currentIndex < first || currentIndex > last) currentIndex = first
    }

    function handleKey(event) {
        const half = Math.max(1, Math.floor(pageSize / 2))
        let next = currentIndex
        const secondG = pendingG
        pendingG = false
        if (event.modifiers & Qt.ControlModifier) {
            switch (event.key) {
            case Qt.Key_F: next += pageSize; break
            case Qt.Key_B: next -= pageSize; break
            case Qt.Key_D: next += half; break
            case Qt.Key_U: next -= half; break
            default: return false
            }
        } else if (event.key === Qt.Key_Return || event.key === Qt.Key_Enter) {
            if (!event.isAutoRepeat && currentIndex >= first && currentIndex <= last && model[currentIndex])
                requested(model[currentIndex].binding)
            return true
        } else if (event.key === Qt.Key_Down) ++next
        else if (event.key === Qt.Key_Up) --next
        else switch (event.text) {
        case "j": ++next; break
        case "k": --next; break
        case "g": if (secondG) next = 0; else pendingG = true; break
        case "G": next = count - 1; break
        case "H": next = first; break
        case "M": next = Math.floor((first + last) / 2); break
        case "L": next = last; break
        default: return false
        }
        if (count) {
            currentIndex = Math.max(0, Math.min(count - 1, next))
            positionViewAtIndex(currentIndex, ListView.Contain)
        }
        return true
    }

    ScrollBar.vertical: ScrollBar { policy: ScrollBar.AsNeeded }
    PanelText {
        visible: list.count === 0
        height: list.rowHeight
        color: Theme.secondary
        text: "No actions configured"
    }
    delegate: Rectangle {
        id: row
        required property var modelData
        width: list.width - (list.contentHeight > list.height ? 14 : 0)
        height: list.rowHeight
        radius: Theme.innerRadius
        color: ListView.isCurrentItem ? Qt.alpha(Theme.accent, 0.16)
               : hover.hovered ? Theme.lightCenter : "transparent"
        PanelText {
            anchors.left: parent.left
            anchors.leftMargin: 12
            anchors.right: hint.left
            anchors.rightMargin: 12
            height: parent.height
            text: row.modelData.label
        }
        PanelText {
            id: hint
            anchors.right: parent.right
            anchors.rightMargin: 12
            height: parent.height
            color: Theme.secondary
            font.pixelSize: Theme.small
            text: row.modelData.binding
        }
        HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: list.requested(row.modelData.binding) }
    }
}
