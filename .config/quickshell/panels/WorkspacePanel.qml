pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Item {
    id: panel
    required property var entries
    signal chosen(int desktop)
    signal actionRequested(string binding)
    implicitWidth: 384 - 2 * Theme.panelPadding
    implicitHeight: menu.implicitHeight + 8
    clip: true

    property string page: ""
    readonly property var openers: [
        { title: "Programs", icon: "󰀻", shortcut: "n" },
        { title: "Scratchpads", icon: "󰖲", shortcut: "s" },
        { title: "System", icon: "󰒓", shortcut: "q" }
    ]
    readonly property var activeMenu: page === "Programs" ? programs.list
                                      : page === "Scratchpads" ? scratchpads.list
                                      : page === "System" ? systemPage.list : null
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
        page = page === title ? "" : title
        if (activeMenu) {
            XMonad.ensureLoaded()
            activeMenu.reset()
        }
    }

    function handleKey(event) {
        if (event.modifiers & (Qt.MetaModifier | Qt.AltModifier)) return false
        const key = event.key
        if (event.modifiers & Qt.ControlModifier) {
            if (activeMenu) return activeMenu.handleKey(event)
            if (key === Qt.Key_F || key === Qt.Key_B)
                select(cursor + (key === Qt.Key_F ? pageSize : -pageSize))
            else if (key === Qt.Key_D || key === Qt.Key_U)
                select(cursor + (key === Qt.Key_D ? 1 : -1) * Math.max(1, Math.floor(pageSize / 2)))
            else return false
            return true
        }
        const opener = !editing && openers.find(item => item.shortcut === event.text)
        if (opener) {
            if (!event.isAutoRepeat) openPage(opener.title)
            return true
        }
        if (activeMenu) {
            if (key !== Qt.Key_Escape && key !== Qt.Key_Left && event.text !== "h")
                return activeMenu.handleKey(event)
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

    component MenuRow: Rectangle {
        id: action
        required property string title
        required property string shortcut
        property string icon: ""
        property bool back: false
        width: panel.width
        height: 42
        radius: Theme.innerRadius
        color: hover.hovered ? Theme.lightCenter : "transparent"
        Behavior on color { ColorAnimation { duration: Motion.hover } }
        PanelText {
            width: 40
            height: parent.height
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons
            text: action.back ? "" : action.icon
            color: hover.hovered ? Theme.accent : Theme.secondary
        }
        PanelText {
            x: 40
            height: parent.height
            text: action.title
            font.bold: action.back
        }
        PanelText {
            anchors.right: parent.right
            anchors.rightMargin: action.back ? 12 : 36
            height: parent.height
            text: action.shortcut
            font.family: "monospace"
            color: hover.hovered ? Theme.accent : Theme.secondary
            font.pixelSize: Theme.small
        }
        PanelText {
            visible: !action.back
            anchors.right: parent.right
            anchors.rightMargin: 12
            height: parent.height
            font.family: Theme.icons
            text: ""
            color: Theme.secondary
        }
        HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: panel.openPage(action.back ? "" : action.title) }
    }

    component Divider: Item {
        width: panel.width
        height: 37
        Rectangle { y: 18; width: parent.width; height: 1; color: Theme.separator }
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
        Repeater {
            model: panel.openers
            delegate: MenuRow {
                required property var modelData
                title: modelData.title
                icon: modelData.icon
                shortcut: modelData.shortcut
            }
        }
        Divider {}
        Item {
            width: panel.width
            height: 34
            PanelText { height: 22; text: "Workspaces"; font.bold: true }
            PanelText {
                anchors.right: parent.right
                height: 22
                color: Theme.secondary
                text: query.text.trim() ? panel.matches.length + (panel.matches.length === 1 ? " match" : " matches")
                                        : panel.entries.length + " total"
            }
        }
        Rectangle {
            width: panel.width
            height: 38
            radius: Theme.innerRadius
            color: Qt.alpha(Theme.text, 0.05)
            border.color: panel.editing ? Theme.accent : "transparent"
            Behavior on border.color { ColorAnimation { duration: Motion.hover } }
            PanelText {
                width: 40
                height: parent.height
                horizontalAlignment: Text.AlignHCenter
                font.family: Theme.icons
                text: "󰍉"
                color: panel.editing ? Theme.accent : Theme.secondary
            }
            PanelText {
                x: 40
                height: parent.height
                visible: !query.text && !panel.editing
                text: "Filter workspaces…"
                color: Theme.secondary
            }
            TextInput {
                id: query
                anchors.fill: parent
                anchors.leftMargin: 40
                anchors.rightMargin: 36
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
            PanelText {
                anchors.right: parent.right
                width: 36
                height: parent.height
                horizontalAlignment: Text.AlignHCenter
                text: query.text ? "×" : panel.editing ? "" : "/"
                color: clearHover.hovered ? Theme.accent : Theme.secondary
                HoverHandler { id: clearHover; enabled: !!query.text; cursorShape: Qt.PointingHandCursor }
            }
            TapHandler {
                onTapped: point => {
                    if (query.text && point.position.x >= parent.width - 36) query.clear()
                    panel.editing = true
                }
            }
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
            Rectangle {
                id: selection
                visible: panel.cursor >= 0
                width: panel.width - (track.visible ? track.width : 0)
                height: 36
                y: 8 + (panel.cursor - panel.first) * height
                radius: Theme.innerRadius
                color: Qt.alpha(Theme.accent, 0.16)
            }
            Repeater {
                model: Math.min(panel.matches.length, panel.pageSize)
                delegate: Rectangle {
                    id: row
                    required property int index
                    readonly property int rank: panel.first + index
                    readonly property var entry: panel.matches[rank]
                    width: selection.width
                    height: selection.height
                    y: 8 + index * height
                    radius: Theme.innerRadius
                    color: hover.hovered && rank !== panel.cursor ? Theme.lightCenter : "transparent"
                    Behavior on color { ColorAnimation { duration: Motion.hover } }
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

    component ActionPage: Page {
        id: section
        readonly property alias list: actions
        MenuRow { title: section.title; shortcut: "Esc"; back: true }
        Divider {}
        ActionMenu {
            id: actions
            page: section.title
            width: panel.width
            height: Math.max(0, panel.height - y - 8)
            onRequested: binding => panel.actionRequested(binding)
        }
    }

    ActionPage { id: programs; title: "Programs" }
    ActionPage { id: scratchpads; title: "Scratchpads" }
    ActionPage { id: systemPage; title: "System" }
}
