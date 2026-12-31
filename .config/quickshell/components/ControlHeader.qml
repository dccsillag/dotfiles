pragma ComponentBehavior: Bound
import QtQuick
import qs

// The heading is informational. Only the optional switch or back affordance
// accepts pointer input; keyboard navigation stays with the owning page.
Item {
    id: header
    required property string title
    required property string summary
    property bool hasSwitch: false
    property bool powered: false
    property bool canSwitch: false
    property bool selected: false
    property bool back: false
    signal toggled()
    signal backRequested()

    width: parent.width
    height: 96
    Column {
        x: 16; y: 8; spacing: 5
        width: parent.width - x - (header.hasSwitch ? 96 : 16)
        PanelText {
            width: parent.width
            text: (header.back ? "‹   " : "") + header.title
            font.bold: true
            font.pixelSize: 22
            color: backHover.hovered ? Theme.accent : Theme.text
            HoverHandler { id: backHover; enabled: header.back; cursorShape: Qt.PointingHandCursor }
            TapHandler { enabled: header.back; onTapped: header.backRequested() }
        }
        PanelText { width: parent.width; text: header.summary; color: Theme.secondary; font.pixelSize: Theme.small }
    }
    ControlSwitch {
        visible: header.hasSwitch
        anchors.right: parent.right; anchors.rightMargin: 12
        y: 17
        powered: header.powered
        selected: header.selected
        enabled: header.canSwitch
        onToggled: header.toggled()
    }
    Rectangle { y: 79; width: parent.width; height: 1; color: Theme.separator }
}
