pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import Quickshell
import qs
import qs.components
import qs.services

Item {
    id: panel
    required property int availableWidth
    required property int availableHeight
    // DetailPanel supplies the side padding and half a pad below the list.
    implicitWidth: Math.min(520, availableWidth - 2 * Theme.panelPadding)
    implicitHeight: Math.min(540, availableHeight - Theme.panelPadding / 2)
    Component.onCompleted: Notifications.reading = true
    Component.onDestruction: Notifications.reading = false

    property bool pendingG: false
    Keys.onPressed: event => { event.accepted = handleKey(event) }

    function handleKey(event) {
        if (event.modifiers & (Qt.MetaModifier | Qt.AltModifier)) return false
        const secondG = pendingG
        pendingG = false
        if (event.modifiers & Qt.ControlModifier) {
            switch (event.key) {
            case Qt.Key_F: list.page(1); break
            case Qt.Key_B: list.page(-1); break
            case Qt.Key_D: list.page(0.5); break
            case Qt.Key_U: list.page(-0.5); break
            default: return false
            }
            return true
        }

        let key = event.text
        switch (event.key) {
        case Qt.Key_Down: key = "j"; break
        case Qt.Key_Up: key = "k"; break
        case Qt.Key_Left: key = "h"; break
        case Qt.Key_Right: key = "l"; break
        case Qt.Key_Delete: key = "x"; break
        case Qt.Key_Enter: case Qt.Key_Return: key = "enter"; break
        }
        const card = list.currentItem && list.inView(list.currentItem) ? list.currentItem : null
        switch (key) {
        case "j": list.select(card ? list.currentIndex + 1 : list.atHeight(0)); break
        case "k": list.select(card ? list.currentIndex - 1 : list.atHeight(1)); break
        case "g":
            if (secondG) list.select(0)
            else pendingG = true
            break
        case "G": list.select(list.count - 1); break
        case "H": list.select(list.atHeight(0)); break
        case "M": list.select(list.atHeight(0.5)); break
        case "L": list.select(list.atHeight(1)); break
        case "h": case "l":
            if (card && card.buttons.length) {
                const step = key === "l" ? 1 : -1
                card.actionIndex = Math.max(-1, Math.min(card.buttons.length - 1, card.actionIndex + step))
            }
            break
        case "enter":
            if (card && !event.isAutoRepeat) {
                const action = card.actionIndex < 0 ? card.entry?.defaultAction : card.buttons[card.actionIndex]
                action?.invoke()
            }
            break
        case "x": if (!event.isAutoRepeat) card?.entry?.dismiss(); break
        case "d": if (!event.isAutoRepeat) Notifications.dnd = !Notifications.dnd; break
        case "C": if (!event.isAutoRepeat) Notifications.clear(); break
        default: return false
        }
        return true
    }

    component HeaderButton: ToolButton {
        id: control
        required property string glyph
        required property string shortcut
        width: 36; height: 36
        padding: 0
        focusPolicy: Qt.NoFocus
        hoverEnabled: true
        opacity: enabled ? 1 : 0.35
        Accessible.name: text
        background: Rectangle {
            radius: 10
            color: Qt.alpha(control.checked ? Theme.medium : Theme.emphasis,
                            control.down ? 0.2 : control.hovered ? 0.14 : control.checked ? 0.12 : 0.05)
            Behavior on color { ColorAnimation { duration: Motion.hover } }
        }
        contentItem: PanelText {
            text: control.glyph
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons
            font.pixelSize: 17
            color: control.checked ? Theme.medium : control.hovered ? Theme.emphasis : Theme.text
        }
        HoverHandler { cursorShape: Qt.PointingHandCursor }
        ToolTip {
            visible: control.hovered && !control.down
            delay: 500
            x: control.width - width
            y: control.height + 6
            padding: 8
            contentItem: PanelText {
                text: control.text + "   ·   " + control.shortcut
                font.pixelSize: Theme.small - 1
            }
            background: Rectangle {
                color: Theme.lightMiddle
                border.color: Theme.separator
                radius: Theme.innerRadius
            }
        }
    }

    Item {
        id: header
        y: Theme.panelPadding / 2
        width: parent.width
        height: 36
        PanelText {
            id: heading
            height: parent.height
            text: "Notifications"
            font.pixelSize: 20
            font.bold: true
        }
        PanelText {
            anchors.left: heading.right
            anchors.leftMargin: 10
            anchors.baseline: heading.baseline
            text: list.count
            color: Theme.secondary
            font.pixelSize: Theme.small
        }
        HeaderButton {
            anchors.right: parent.right
            text: "Do not disturb"
            shortcut: "d"
            glyph: checked ? "" : ""
            checkable: true
            checked: Notifications.dnd
            onToggled: Notifications.dnd = checked
        }
    }
    ListView {
        id: list
        y: header.y + header.height + 20
        width: parent.width
        height: Math.max(0, panel.height - y)
        spacing: 8
        clip: true
        boundsBehavior: Flickable.StopAtBounds
        currentIndex: -1
        keyNavigationEnabled: false
        highlightMoveDuration: 0

        // Card heights vary with wrapping and actions. Measure the viewport,
        // including the case where the requested point falls between cards.
        function atHeight(fraction) {
            const y = contentY + fraction * height
            let nearest = -1, distance = Infinity
            for (let i = 0; i < count; ++i) {
                const item = itemAtIndex(i)
                if (!item || !inView(item)) continue
                // Don't jump to a sliver of the previous/next card at an edge.
                const inset = Math.min(item.height / 2, height / 2)
                const gap = Math.max(item.y + inset - y, y - item.y - item.height + inset, 0)
                if (gap < distance) { nearest = i; distance = gap }
            }
            return nearest
        }
        function inView(item) {
            return item.y < contentY + height && item.y + item.height > contentY
        }
        function select(index) {
            if (!count) return
            cancelFlick()
            currentIndex = Math.max(0, Math.min(count - 1, index))
            positionViewAtIndex(currentIndex, ListView.Contain)
        }
        function page(fraction) {
            if (!count) return
            cancelFlick()
            const down = fraction > 0
            if (down ? atYEnd : atYBeginning) {
                select(down ? count - 1 : 0)
                return
            }
            // Keep the cursor near the same screen position, even when a
            // single message spans more than one page.
            const line = currentItem ? (currentItem.y + currentItem.height / 2 - contentY) / height
                                     : down ? 0 : 1
            contentY = Math.max(originY, Math.min(originY + contentHeight - height,
                                                   contentY + fraction * height))
            forceLayout()
            currentIndex = atHeight(Math.max(0, Math.min(1, line)))
        }
        onMovementEnded: if (currentItem && !inView(currentItem)) currentIndex = -1
        model: ScriptModel { values: Notifications.history }
        delegate: NotificationCard {
            required property var modelData
            // Reserve the scrollbar gutter even while the list fits.
            width: list.width - scroll.width - 4
            entry: modelData
            selected: ListView.isCurrentItem
        }
        ScrollBar.vertical: ControlScrollBar { id: scroll }
        ListWheel { viewport: list }
        PanelText {
            anchors.centerIn: parent
            visible: !list.count
            color: Theme.secondary
            text: "No notifications"
        }
    }
}
