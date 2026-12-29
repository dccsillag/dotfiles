pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import qs
import qs.services

Flickable {
    id: list
    required property string page
    signal requested(string binding)
    readonly property var model: XMonad.pages[page] ?? []
    readonly property int count: model.length
    readonly property bool hasIcons: model.some(entry => entry.icon)
    readonly property int rowHeight: 34
    readonly property int groupGap: 16
    property int currentIndex: -1
    property bool pendingG: false

    // Share exact row positions between rendering and keyboard navigation.
    // Gaps are not delegates and never get a cursor or a click target.
    readonly property var tops: {
        let y = 0
        return model.map((entry, i) => {
            if (i && entry.group !== model[i - 1].group) y += groupGap
            const top = y
            y += rowHeight
            return top
        })
    }
    readonly property int first: tops.findIndex(y => y >= contentY)
    readonly property int last: {
        const outside = tops.findIndex(y => y + rowHeight > contentY + height)
        return (outside < 0 ? count : outside) - 1
    }
    readonly property int pageSize: Math.max(1, last - first + 1)
    contentWidth: width
    contentHeight: count ? tops[count - 1] + rowHeight : 0
    clip: true
    boundsBehavior: Flickable.StopAtBounds

    function reset() {
        pendingG = false
        currentIndex = count ? 0 : -1
        cancelFlick()
        contentY = 0
    }
    onModelChanged: Qt.callLater(reset)
    onMovementEnded: {
        // Never leave Enter pointing at an off-screen action after mouse scrolling.
        if (first >= 0 && (currentIndex < first || currentIndex > last)) currentIndex = first
    }

    function groupStart(step) {
        const here = model[currentIndex]?.group
        let i = currentIndex
        while (model[i] && model[i].group === here) i += step
        if (!model[i]) return currentIndex
        while (i > 0 && model[i - 1].group === model[i].group) --i
        return i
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
        case "J": next = groupStart(1); break
        case "K": next = groupStart(-1); break
        case "g": if (secondG) next = 0; else pendingG = true; break
        case "G": next = count - 1; break
        case "H": next = first; break
        case "M": next = Math.floor((first + last) / 2); break
        case "L": next = last; break
        default: return false
        }
        if (count) {
            cancelFlick()
            currentIndex = Math.max(0, Math.min(count - 1, next))
            const top = tops[currentIndex]
            contentY = Math.max(top + rowHeight - height, Math.min(top, contentY))
        }
        return true
    }

    ScrollBar.vertical: ScrollBar {
        id: bar
        policy: ScrollBar.AsNeeded
        visible: size < 1
        hoverEnabled: true
        padding: 0
        background: null
        contentItem: Item {
            implicitWidth: 12
            Rectangle {
                anchors.right: parent.right
                height: parent.height
                width: bar.hovered || bar.pressed ? 6 : 4
                radius: width / 2
                color: bar.pressed ? Theme.accent : bar.hovered ? Theme.secondary : Theme.inactive
            }
        }
    }

    // Reserve the same final-chord column for every binding on this page.
    FontMetrics { id: metrics; font.family: "monospace"; font.pixelSize: Theme.small }
    readonly property real chordWidth: model.reduce((width, entry) => {
        const chord = entry.binding.trim().split(/\s+/).pop()
        return Math.max(width, Math.ceil(metrics.advanceWidth(chord)))
    }, 0)
    PanelText {
        visible: list.count === 0
        height: list.rowHeight
        color: Theme.secondary
        text: "No actions configured"
    }
    Repeater { model: list.model; delegate: ActionRow {} }

    component ActionRow: Rectangle {
        id: row
        required property int index
        required property var modelData
        readonly property bool selected: index === list.currentIndex
        readonly property var chords: modelData.binding.trim().split(/\s+/)
        y: list.tops[index]
        width: list.width - (list.contentHeight > list.height ? 14 : 0)
        height: list.rowHeight
        radius: Theme.innerRadius
        color: selected ? Qt.alpha(Theme.accent, 0.16)
               : hover.hovered ? Theme.lightCenter : "transparent"
        PanelText {
            width: 40
            height: parent.height
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons
            color: row.selected ? Theme.accent : Theme.secondary
            text: row.modelData.icon
        }
        PanelText {
            anchors.left: parent.left
            anchors.leftMargin: list.hasIcons ? 40 : 12
            anchors.right: hint.left
            anchors.rightMargin: 12
            height: parent.height
            text: row.modelData.label
        }
        Row {
            id: hint
            anchors.right: parent.right
            anchors.rightMargin: 12
            height: parent.height
            spacing: 8
            PanelText {
                height: parent.height
                font: metrics.font
                color: Theme.inactive
                text: row.chords.slice(0, -1).join(" ")
            }
            PanelText {
                width: list.chordWidth
                height: parent.height
                font: metrics.font
                horizontalAlignment: Text.AlignRight
                color: row.selected ? Theme.text : Theme.secondary
                text: row.chords[row.chords.length - 1]
            }
        }
        HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: list.requested(row.modelData.binding) }
    }
}
