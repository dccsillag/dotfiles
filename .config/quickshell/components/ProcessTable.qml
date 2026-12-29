pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.services

Item {
    id: table
    property bool byMemory: false
    property var held: null
    readonly property var frame: held ?? sampler.item?.snapshot
    readonly property var rows: {
        if (!frame) return []
        const omitted = frame.total - frame.rows.length
        if (omitted <= 0) return frame.rows
        const summary = "… and " + omitted + (omitted === 1 ? " more process" : " more processes")
        return frame.rows.concat({ summary: summary })
    }
    readonly property int rowHeight: 24
    readonly property int pageSize: Math.max(1, Math.floor(body.height / rowHeight))
    readonly property int last: Math.min(first + pageSize, rows.length) - 1
    property int first: 0
    property int cursor: -1
    property bool pendingG: false

    Component { id: cpuSource; ProcessStats { byMemory: false } }
    Component { id: ramSource; ProcessStats { byMemory: true } }
    Loader {
        id: sampler
        sourceComponent: table.byMemory ? ramSource : cpuSource
    }

    function resume() {
        pendingG = false
        cursor = -1
        first = 0
        held = null
    }

    function sort(memory) {
        resume()
        byMemory = memory
    }

    function select(index) {
        if (!rows.length) return
        held = frame
        cursor = Math.max(0, Math.min(index, rows.length - 1))
        first = Math.max(cursor - pageSize + 1, Math.min(first, cursor))
    }

    function scroll(delta) {
        if (!rows.length) return
        held = frame
        first = Math.max(0, Math.min(first + delta, rows.length - pageSize))
        if (cursor >= 0) cursor = Math.max(first, Math.min(last, cursor + delta))
    }

    onPageSizeChanged: {
        first = Math.max(0, Math.min(first, rows.length - pageSize))
        if (cursor > last) first = cursor - pageSize + 1
    }

    function handleKey(event) {
        if (event.modifiers & (Qt.AltModifier | Qt.MetaModifier)) return false
        if (event.key === Qt.Key_Escape) {
            if (!held && !pendingG) return false
            resume()
            return true
        }
        if (event.modifiers & Qt.ControlModifier) {
            pendingG = false
            const half = Math.max(1, Math.floor(pageSize / 2))
            switch (event.key) {
            case Qt.Key_F: scroll(pageSize); break
            case Qt.Key_B: scroll(-pageSize); break
            case Qt.Key_D: scroll(half); break
            case Qt.Key_U: scroll(-half); break
            default: return false
            }
            return true
        }
        let key = event.text
        switch (event.key) {
        case Qt.Key_Up: key = "k"; break
        case Qt.Key_Down: key = "j"; break
        case Qt.Key_Left: key = "h"; break
        case Qt.Key_Right: key = "l"; break
        }
        if (!key) return false
        const secondG = pendingG
        pendingG = false
        switch (key) {
        case "c": sort(false); break
        case "m": sort(true); break
        case " ":
            if (event.isAutoRepeat) break
            if (held) resume()
            else if (frame) held = frame
            break
        case "h": scroll(-pageSize); break
        case "l": scroll(pageSize); break
        case "j": select(cursor < 0 ? first : cursor + 1); break
        case "k": select(cursor < 0 ? last : cursor - 1); break
        case "H": select(first); break
        case "M": select(Math.floor((first + last) / 2)); break
        case "L": select(last); break
        case "G": select(rows.length - 1); break
        case "g":
            if (secondG) select(0)
            else pendingG = true
            break
        default: return false
        }
        return true
    }
    Keys.onPressed: event => { event.accepted = handleKey(event) }

    PanelText { height: 22; text: "Processes"; font.bold: true }
    PanelText {
        anchors.right: parent.right
        height: 22
        color: Theme.secondary
        text: (table.held ? "Paused · " : "") + (table.frame ? table.frame.total + " total" : "—")
    }

    component Cell: PanelText {
        height: table.rowHeight
        horizontalAlignment: Text.AlignRight
        font.features: { "tnum": 1 }
        font.pixelSize: Theme.small
    }

    component Line: Item {
        id: line
        property bool heading: false
        property var entry: null
        width: table.width - 16
        height: table.rowHeight
        Row {
            visible: !line.entry?.summary
            spacing: 12
            Cell {
                width: line.width - 64 - 68 - 60 - 3 * parent.spacing
                horizontalAlignment: Text.AlignLeft
                font.family: line.heading ? Theme.family : "monospace"
                color: line.heading ? Theme.secondary : Theme.text
                text: line.heading ? "Name" : line.entry?.name ?? ""
            }
            Cell {
                width: 68
                text: line.heading ? (table.byMemory ? "CPU" : "CPU ↓") : line.entry?.cpu ?? ""
                color: !line.heading ? Theme.text : table.byMemory ? Theme.secondary : Theme.accent
                HoverHandler { enabled: line.heading; cursorShape: Qt.PointingHandCursor }
                TapHandler { enabled: line.heading; onTapped: table.sort(false) }
            }
            Cell {
                width: 60
                text: line.heading ? (table.byMemory ? "RAM ↓" : "RAM") : line.entry?.ram ?? ""
                color: !line.heading ? Theme.text : table.byMemory ? Theme.accent : Theme.secondary
                HoverHandler { enabled: line.heading; cursorShape: Qt.PointingHandCursor }
                TapHandler { enabled: line.heading; onTapped: table.sort(true) }
            }
            Cell { width: 64; color: Theme.inactive; text: line.heading ? "PID" : line.entry?.pid ?? "" }
        }
    }

    Line { y: 30; heading: true }
    Item {
        id: body
        y: 30 + table.rowHeight
        width: table.width
        height: Math.max(0, table.height - y)
        // Only instantiate visible rows. Keep the delegates stable between samples.
        Repeater {
            model: Math.min(table.pageSize, table.rows.length)
            delegate: Line {
                id: row
                required property int index
                readonly property int rank: table.first + index
                entry: table.rows[rank]
                // Spread spare pixels between rows, keeping both edges aligned.
                y: Math.round(index * (body.height - height) / Math.max(1, table.pageSize - 1))
                PanelText {
                    anchors.fill: parent
                    color: Theme.inactive
                    font.pixelSize: Theme.small
                    text: row.entry?.summary ?? ""
                }
                Rectangle {
                    anchors.fill: parent
                    anchors.leftMargin: -6
                    anchors.rightMargin: -6
                    z: -1
                    radius: 4
                    visible: row.rank === table.cursor || hover.hovered
                    color: row.rank === table.cursor ? Theme.accent : Theme.text
                    opacity: row.rank === table.cursor ? 0.16 : 0.06
                }
                HoverHandler { id: hover }
                TapHandler { onTapped: table.select(row.rank) }
            }
        }
    }
    PanelWheel {
        property real remainder: 0
        onScroll: (pixels, angle) => {
            remainder += pixels ? pixels / table.rowHeight : angle / 40
            const steps = Math.trunc(remainder)
            remainder -= steps
            if (steps) table.scroll(-steps)
        }
    }
    PanelText {
        anchors.centerIn: parent
        visible: !table.frame
        color: Theme.secondary
        text: sampler.item?.running ? "Sampling…" : "Process data unavailable"
    }
    MouseArea {
        id: track
        anchors.right: parent.right
        y: body.y
        width: 12
        height: body.height
        visible: table.rows.length > table.pageSize
        hoverEnabled: true
        property real grabOffset: 0

        function moveThumb(pos) {
            const target = Math.round((pos - grabOffset) * table.rows.length / height)
            table.scroll(target - table.first)
        }
        onPressed: mouse => {
            const offset = mouse.y - thumb.y
            grabOffset = offset >= 0 && offset <= thumb.height ? offset : thumb.height / 2
            moveThumb(mouse.y)
        }
        onPositionChanged: mouse => { if (pressed) moveThumb(mouse.y) }

        Rectangle {
            id: thumb
            anchors.right: parent.right
            width: track.containsMouse || track.pressed ? 6 : 4
            radius: width / 2
            height: track.height * table.pageSize / Math.max(table.rows.length, 1)
            y: track.height * table.first / Math.max(table.rows.length, 1)
            color: track.pressed ? Theme.accent : track.containsMouse || table.held ? Theme.inactive : Theme.separator
        }
    }
}
