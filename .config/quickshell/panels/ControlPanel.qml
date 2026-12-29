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

    // Pass the animated cutout to the popup so the tint reaches its rounded
    // edges, including the padding outside the control panel's content clip.
    property real tabTop: sidebar.activeTop
    property real tabHeight: sidebar.activeHeight
    Behavior on tabTop { NumberAnimation { duration: Motion.workspace; easing.type: Motion.workspaceCurve } }
    Behavior on tabHeight { NumberAnimation { duration: Motion.workspace; easing.type: Motion.workspaceCurve } }
    readonly property rect sidebarTab: Qt.rect(Theme.panelPadding, (sidebar.y + tabTop) * content.scale,
                                               content.split * content.scale, tabHeight * content.scale)

    readonly property var pages: [
        { title: "Audio", icon: "󰕾", key: "a" },
        { title: "Bluetooth", icon: "󰂯", key: "b" },
        { title: "Wi-Fi", icon: "󰤨", key: "w" },
        { title: "Screen", icon: "󰍹", key: "d" },
        { title: "Programs", icon: "󰀻", key: "n", action: true },
        { title: "Scratchpads", icon: "󰖲", key: "s", action: true },
        { title: "System", icon: "󰒓", key: "q", action: true }
    ]
    property int cursor: 0
    readonly property string page: pages[cursor].title
    readonly property var activePage: cursor < slots.count ? slots.itemAt(cursor)?.item ?? null : null
    readonly property var menu: pages[cursor].action ? activePage?.list ?? null : null

    function select(index) {
        if (index < 0 || index >= pages.length) return
        cursor = index
        if (menu) {
            XMonad.ensureLoaded()
            menu.reset()
        }
    }

    function handleKey(event) {
        if (event.modifiers & (Qt.MetaModifier | Qt.AltModifier)) return false
        if (event.modifiers & Qt.ControlModifier) return menu ? menu.handleKey(event) : false
        const tab = event.key === Qt.Key_Tab || event.key === Qt.Key_Backtab
        if (tab || event.text === "J" || event.text === "K") {
            const backwards = tab ? event.key === Qt.Key_Backtab || (event.modifiers & Qt.ShiftModifier)
                                  : event.text === "K"
            select(cursor + (backwards ? -1 : 1))
            return true
        }
        const shortcut = pages.findIndex(p => p.key === event.text)
        if (shortcut >= 0) {
            if (!event.isAutoRepeat) select(shortcut)
            return true
        }
        // Unhandled Escape falls through to the popup's close policy.
        return menu ? menu.handleKey(event) : (activePage?.handleKey(event) ?? false)
    }
    // Forward editing keys before interpreting sidebar shortcuts. Even keys
    // ignored by TextInput must not switch pages or activate another control.
    readonly property bool joiningWifi: page === "Wi-Fi" && !!activePage?.joining
    Keys.forwardTo: joiningWifi && activePage.joinTarget ? [activePage.joinTarget] : []
    Keys.onPressed: event => { event.accepted = joiningWifi || handleKey(event) }

    AudioState { id: sound }
    BluetoothInfo { id: bluetoothInfo }
    WifiInfo { id: wifiInfo; browsing: panel.page === "Wi-Fi" }
    ScreenInfo { id: displays }
    Item {
        id: content
        width: 960
        readonly property real split: sidebar.width + Theme.panelPadding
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
            wifi: wifiInfo
            screenSummary: displays.summary
            current: panel.cursor
            onChosen: index => panel.select(index)
        }
        Item {
            x: content.split + Theme.panelPadding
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
                    sourceComponent: modelData.action ? actions : modelData.title === "Audio" ? audioControls
                                     : modelData.title === "Bluetooth" ? bluetoothControls
                                     : modelData.title === "Wi-Fi" ? wifiControls : displayControls
                    Component {
                        id: wifiControls
                        WifiPage {
                            info: wifiInfo
                            showCursor: slot.enabled
                        }
                    }
                    Component {
                        id: bluetoothControls
                        BluetoothPage {
                            info: bluetoothInfo
                            showCursor: slot.enabled
                        }
                    }
                    Component {
                        id: audioControls
                        AudioPage {
                            info: sound
                            showCursor: slot.enabled
                        }
                    }
                    Component {
                        id: displayControls
                        ScreenPage {
                            info: displays
                            showCursor: slot.enabled
                        }
                    }
                    Component {
                        id: actions
                        Item {
                            readonly property alias list: menuList
                            ControlHeader {
                                id: menuHeader
                                title: slot.modelData.title
                                readonly property string unit: title === "Programs" ? "application"
                                                               : title === "Scratchpads" ? "scratchpad" : "action"
                                summary: menuList.count + " " + unit + (menuList.count === 1 ? "" : "s")
                            }
                            ActionMenu {
                                id: menuList
                                y: menuHeader.height; width: parent.width
                                height: Math.max(0, parent.height - y)
                                page: slot.modelData.title
                                showCursor: slot.enabled
                                onRequested: binding => panel.actionRequested(binding)
                            }
                        }
                    }
                }
            }
        }
    }
}
