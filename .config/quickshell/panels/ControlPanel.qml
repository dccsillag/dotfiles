pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services
import "controls"

Item {
    id: panel
    required property real availableWidth
    required property real availableHeight
    signal actionRequested(string binding)
    implicitWidth: Math.ceil(content.width * content.scale)
    implicitHeight: Math.ceil(content.height * content.scale)

    readonly property var pages: [
        { title: "Audio", icon: "󰕾", key: "a" },
        { title: "Bluetooth", icon: "󰂯", key: "b" },
        { title: "Wi-Fi", icon: "󰤨", key: "w", pending: true },
        { title: "Screen", icon: "󰍹", key: "d" },
        { title: "Programs", icon: "󰀻", key: "n", action: true },
        { title: "Scratchpads", icon: "󰖲", key: "s", action: true },
        { title: "System", icon: "󰒓", key: "q", action: true }
    ]
    property int cursor: 0
    property bool inside: false
    property bool pendingG: false
    readonly property string page: pages[cursor].title
    readonly property var activePage: cursor < slots.count ? slots.itemAt(cursor)?.item ?? null : null
    readonly property var menu: pages[cursor].action ? activePage : null

    function select(index, enter) {
        pendingG = false
        cursor = Math.max(0, Math.min(pages.length - 1, index))
        inside = enter
        if (menu) {
            XMonad.ensureLoaded()
            menu.reset()
        }
    }

    function handleKey(event) {
        if (event.modifiers & (Qt.MetaModifier | Qt.AltModifier)) return false
        const key = event.key
        const secondG = pendingG
        pendingG = false
        if (event.modifiers & Qt.ControlModifier)
            return inside && menu ? menu.handleKey(event) : false
        const shortcut = pages.findIndex(p => p.key === event.text)
        if (shortcut >= 0) {
            if (!event.isAutoRepeat) select(shortcut, true)
        } else if (inside) {
            if (!menu && !pages[cursor].pending && activePage?.handleKey(event)) return true
            if (key === Qt.Key_Escape || (menu && (key === Qt.Key_Left || event.text === "h")))
                inside = false
            else if (menu) return menu.handleKey(event)
            else return false
        } else if (key === Qt.Key_Down || event.text === "j") select(cursor + 1, false)
        else if (key === Qt.Key_Up || event.text === "k") select(cursor - 1, false)
        else if (key === Qt.Key_Right || key === Qt.Key_Return || key === Qt.Key_Enter || event.text === "l")
            inside = true
        else if (event.text === "G") select(pages.length - 1, false)
        else if (event.text === "g") {
            if (secondG) select(0, false)
            else pendingG = true
        } else return false // Let the popup handle Esc and the bar handle Super chords.
        return true
    }
    Keys.onPressed: event => { event.accepted = handleKey(event) }

    AudioState { id: sound }
    BluetoothInfo { id: bluetoothInfo }
    ScreenInfo { id: displays }
    Item {
        id: content
        width: 960
        // DetailPanel supplies the other half of the bottom padding.
        height: sidebar.y + sidebar.implicitHeight + Theme.panelPadding / 2
        transformOrigin: Item.TopLeft
        scale: Math.min(1, (panel.availableWidth - 2 * Theme.panelPadding) / width,
                        (panel.availableHeight - Theme.panelPadding / 2) / height)
        ControlSidebar {
            id: sidebar
            y: Theme.panelPadding
            width: 308
            pages: panel.pages
            audioSummary: sound.summary
            bluetooth: bluetoothInfo
            screenSummary: displays.summary
            current: panel.cursor
            showCursor: !panel.inside
            onChosen: index => panel.select(index, true)
        }
        Rectangle {
            id: divider
            x: sidebar.width + Theme.panelPadding
            y: sidebar.y
            width: 1; height: sidebar.implicitHeight
            color: Theme.separator
        }
        Item {
            x: divider.x + divider.width + Theme.panelPadding
            y: sidebar.y
            width: parent.width - x
            height: sidebar.implicitHeight
            Repeater {
                id: slots
                model: panel.pages
                delegate: Loader {
                    id: slot
                    required property var modelData
                    anchors.fill: parent
                    enabled: panel.page === modelData.title
                    opacity: enabled ? 1 : 0
                    visible: opacity > 0
                    Behavior on opacity { NumberAnimation { duration: Motion.workspace } }
                    sourceComponent: modelData.action ? actions : modelData.pending ? placeholder
                                     : modelData.title === "Audio" ? audioControls
                                     : modelData.title === "Bluetooth" ? bluetoothControls : displayControls
                    Component {
                        id: bluetoothControls
                        BluetoothPage {
                            info: bluetoothInfo
                            showCursor: panel.inside && slot.enabled
                            onInteracted: panel.inside = true
                        }
                    }
                    Component {
                        id: audioControls
                        AudioPage {
                            info: sound
                            showCursor: panel.inside && slot.enabled
                            onInteracted: panel.inside = true
                        }
                    }
                    Component {
                        id: displayControls
                        ScreenPage {
                            info: displays
                            showCursor: panel.inside
                            onInteracted: panel.inside = true
                        }
                    }
                    Component {
                        id: actions
                        ActionMenu {
                            page: slot.modelData.title
                            showCursor: panel.inside
                            onRequested: binding => panel.actionRequested(binding)
                        }
                    }
                    Component {
                        id: placeholder
                        Item {
                            Column {
                                anchors.centerIn: parent
                                spacing: 14
                                PanelText {
                                    anchors.horizontalCenter: parent.horizontalCenter
                                    font.family: Theme.icons
                                    font.pixelSize: 36
                                    color: Theme.inactive
                                    text: slot.modelData.icon
                                }
                                PanelText {
                                    color: Theme.secondary
                                    text: slot.modelData.title + " controls not yet available"
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
