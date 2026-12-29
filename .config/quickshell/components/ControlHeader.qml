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
    Rectangle {
        visible: header.hasSwitch
        anchors.right: parent.right; anchors.rightMargin: 12
        y: 17; width: 56; height: 36; radius: 18
        color: "transparent"
        border.width: 2
        border.color: header.selected && header.canSwitch ? Theme.accent : hover.hovered ? Theme.secondary : "transparent"
        Rectangle {
            anchors.centerIn: parent
            width: 44; height: 24; radius: 12
            opacity: header.canSwitch ? 1 : 0.45
            color: header.powered ? Theme.accent : Theme.separator
            Rectangle {
                x: header.powered ? 23 : 3; y: 3
                width: 18; height: 18; radius: 9
                color: header.powered ? Theme.accentText : Theme.text
                Behavior on x { NumberAnimation { duration: Motion.hover } }
            }
        }
        HoverHandler { id: hover; enabled: header.canSwitch; cursorShape: Qt.PointingHandCursor }
        TapHandler { enabled: header.canSwitch; onTapped: header.toggled() }
    }
    Rectangle { y: 79; width: parent.width; height: 1; color: Theme.separator }
}
