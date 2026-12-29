pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components

Item {
    id: panel
    required property var entries
    signal chosen(int desktop)
    implicitWidth: 384 - 2 * Theme.panelPadding
    implicitHeight: menu.implicitHeight + 8
    clip: true

    property string page: ""
    property bool editing: false
    property bool pendingG: false
    property int cursor: -1
    property int first: 0
    readonly property int pageSize: Math.max(1, Math.min(10, entries.length))
    readonly property var matches: {
        const needle = query.text.trim().toLowerCase()
        return needle ? entries.filter(entry => entry.name.toLowerCase().includes(needle)) : entries
    }

    function select(index) {
        cursor = Math.min(Math.max(0, index), matches.length - 1)
        first = Math.max(0, Math.min(first, cursor, matches.length - pageSize), cursor - pageSize + 1)
    }

    function resetSelection() {
        first = 0
        select(query.text ? 0 : matches.findIndex(entry => entry.active))
    }
    Component.onCompleted: resetSelection()
    onMatchesChanged: resetSelection()

    function openPage(title) {
        editing = false
        pendingG = false
        page = title
    }

    function handleKey(event) {
        if (event.modifiers & (Qt.MetaModifier | Qt.AltModifier)) return false
        const key = event.key
        if (event.modifiers & Qt.ControlModifier) {
            if (key === Qt.Key_P) openPage("Programs")
            else if (key === Qt.Key_S) openPage("System")
            else if (!page && (key === Qt.Key_F || key === Qt.Key_B))
                select(cursor + (key === Qt.Key_F ? pageSize : -pageSize))
            else if (!page && (key === Qt.Key_D || key === Qt.Key_U))
                select(cursor + (key === Qt.Key_D ? 1 : -1) * Math.max(1, Math.floor(pageSize / 2)))
            else return false
            return true
        }
        if (page) {
            if (key !== Qt.Key_Escape && key !== Qt.Key_Left && event.text !== "h") return false
            openPage("")
            return true
        }
        const secondG = pendingG
        pendingG = false
        if (key === Qt.Key_Escape) {
            if (!editing && !query.text) return false
            editing = false
            query.clear()
            resetSelection()
        } else if (key === Qt.Key_Return || key === Qt.Key_Enter) {
            if (matches[cursor]) chosen(matches[cursor].desktop)
        } else if (key === Qt.Key_Down) select(cursor + 1)
        else if (key === Qt.Key_Up) select(cursor - 1)
        else if (editing) return false // Let TextInput handle ordinary editing keys.
        else switch (event.text) {
        case "/": editing = true; break
        case "j": select(cursor + 1); break
        case "k": select(cursor - 1); break
        case "g": if (secondG) select(0); else pendingG = true; break
        case "G": select(matches.length - 1); break
        case "H": select(first); break
        case "M": select(first + Math.floor((pageSize - 1) / 2)); break
        case "L": select(first + pageSize - 1); break
        default: return false
        }
        return true
    }

    // Keep the bar's popup key grab, including the existing Super+Q chords.
    Keys.forwardTo: editing ? [query] : []
    Keys.onPressed: event => { if (!editing) event.accepted = handleKey(event) }

    component Opener: Item {
        id: opener
        required property string title
        required property string shortcut
        width: panel.width
        height: 40
        PanelText {
            height: parent.height
            text: opener.title + "…"
            color: hover.hovered ? Theme.accent : Theme.text
        }
        PanelText {
            anchors.right: parent.right
            height: parent.height
            text: opener.shortcut
            color: Theme.secondary
            font.pixelSize: Theme.small
        }
        HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: panel.openPage(opener.title) }
    }

    component Page: Column {
        required property string title
        readonly property bool current: panel.page === title
        enabled: current
        visible: opacity > 0
        opacity: current ? 1 : 0
        x: (title ? 1 : -1) * Motion.workspaceTravel * (1 - opacity)
        topPadding: 16
        Behavior on opacity {
            NumberAnimation { duration: Motion.workspace; easing.type: Motion.workspaceCurve }
        }
    }

    Page {
        id: menu
        title: ""
        Opener { title: "Programs"; shortcut: "Ctrl+P" }
        Opener { title: "System"; shortcut: "Ctrl+S" }
        PanelText {
            height: 50
            topPadding: 14
            text: "Workspaces"
            font.bold: true
        }
        Rectangle {
            width: panel.width
            height: 36
            radius: Theme.innerRadius
            color: Theme.background
            border.color: panel.editing ? Theme.accent : Theme.separator
            PanelText {
                anchors.fill: parent
                leftPadding: 12
                visible: !query.text && !panel.editing
                text: "/   Filter workspaces…"
                color: Theme.inactive
            }
            TextInput {
                id: query
                anchors.fill: parent
                anchors.leftMargin: 12
                anchors.rightMargin: 12
                verticalAlignment: TextInput.AlignVCenter
                font.family: Theme.family
                font.pixelSize: Theme.body
                color: Theme.text
                clip: true
                activeFocusOnPress: false
                readOnly: !panel.editing
                cursorVisible: panel.editing
                Keys.onPressed: event => { event.accepted = panel.handleKey(event) }
            }
            TapHandler { onTapped: panel.editing = true }
        }
        Item {
            width: panel.width
            // Keep the popup stationary as the filter narrows the list.
            height: 8 + panel.pageSize * 36
            PanelText {
                y: 8
                height: 36
                visible: !panel.matches.length
                text: panel.entries.length ? "No matching workspaces" : "No workspaces"
                color: Theme.secondary
            }
            Repeater {
                model: Math.min(panel.matches.length, panel.pageSize)
                delegate: Rectangle {
                    id: row
                    required property int index
                    readonly property int rank: panel.first + index
                    readonly property var entry: panel.matches[rank]
                    width: panel.width - (track.visible ? track.width : 0)
                    height: 36
                    y: 8 + index * height
                    radius: Theme.innerRadius
                    color: rank === panel.cursor ? Qt.alpha(Theme.accent, 0.16)
                           : hover.hovered ? Theme.lightCenter : "transparent"
                    PanelText {
                        anchors.fill: parent
                        leftPadding: 12
                        rightPadding: 32
                        text: row.entry?.name ?? ""
                        color: row.entry?.active ? Theme.accent : Theme.text
                        font.bold: !!row.entry?.active
                    }
                    Rectangle {
                        anchors.right: parent.right
                        anchors.rightMargin: 14
                        anchors.verticalCenter: parent.verticalCenter
                        width: 6; height: 6; radius: 3
                        color: Theme.accent
                        visible: !!row.entry?.active
                    }
                    HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
                    TapHandler { onTapped: { if (row.entry) panel.chosen(row.entry.desktop) } }
                }
            }
            MouseArea {
                id: track
                anchors.right: parent.right
                y: 8
                width: 12
                height: parent.height - y
                visible: panel.matches.length > panel.pageSize
                hoverEnabled: true
                property real grabOffset: 0
                readonly property int maxFirst: Math.max(0, panel.matches.length - panel.pageSize)

                function moveThumb(pos) {
                    if (!maxFirst) return
                    const target = Math.round((pos - grabOffset) * maxFirst / (height - thumb.height))
                    panel.first = Math.max(0, Math.min(target, maxFirst))
                    panel.select(Math.max(panel.first, Math.min(panel.cursor, panel.first + panel.pageSize - 1)))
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
                    height: Math.max(20, track.height * panel.pageSize / (track.maxFirst + panel.pageSize))
                    y: (track.height - height) * panel.first / Math.max(1, track.maxFirst)
                    color: track.pressed ? Theme.accent : track.containsMouse ? Theme.secondary : Theme.inactive
                }
            }
            WheelHandler {
                onWheel: event => {
                    if (event.angleDelta.y) panel.select(panel.cursor + (event.angleDelta.y > 0 ? -1 : 1))
                }
            }
        }
    }

    // Preview only: no launcher or session actions are wired up yet.
    component Preview: Page {
        id: preview
        required property var actions
        PanelText {
            width: panel.width
            height: 40
            text: "‹   " + preview.title
            font.bold: true
            color: back.hovered ? Theme.accent : Theme.text
            HoverHandler { id: back; cursorShape: Qt.PointingHandCursor }
            TapHandler { onTapped: panel.openPage("") }
        }
        PanelText { text: "Preview only"; color: Theme.inactive; height: 32 }
        Repeater {
            model: preview.actions
            delegate: PanelText {
                required property string modelData
                height: 34
                text: modelData
                color: Theme.secondary
            }
        }
    }

    Preview {
        title: "Programs"
        actions: ["Launch application…", "Terminal", "Browser", "Editor"]
    }
    Preview {
        title: "System"
        actions: ["Suspend", "Quit XMonad", "Restart computer", "Power off"]
    }
}
