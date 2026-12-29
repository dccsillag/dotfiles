pragma ComponentBehavior: Bound
import QtQuick
import qs

Rectangle {
    id: row
    required property string title
    required property string summary
    required property bool powered
    required property bool canSwitch
    required property bool selected
    signal toggled()

    height: 76
    radius: Theme.innerRadius
    color: selected ? Qt.alpha(Theme.accent, 0.14) : hover.hovered ? Theme.lightCenter : "transparent"
    Column {
        x: 16; width: parent.width - 110; spacing: 4
        anchors.verticalCenter: parent.verticalCenter
        PanelText { text: row.title; font.bold: true; font.pixelSize: 18 }
        PanelText { width: parent.width; text: row.summary; color: Theme.secondary; font.pixelSize: Theme.small }
    }
    Rectangle {
        anchors.right: parent.right; anchors.rightMargin: 18
        anchors.verticalCenter: parent.verticalCenter
        width: 44; height: 24; radius: 12
        opacity: row.canSwitch ? 1 : 0.45
        color: row.powered ? Theme.accent : Theme.separator
        Rectangle {
            x: row.powered ? 23 : 3; y: 3
            width: 18; height: 18; radius: 9
            color: row.powered ? Theme.accentText : Theme.text
            Behavior on x { NumberAnimation { duration: Motion.hover } }
        }
    }
    HoverHandler { id: hover; enabled: row.canSwitch; cursorShape: Qt.PointingHandCursor }
    TapHandler { enabled: row.canSwitch; onTapped: row.toggled() }
}
