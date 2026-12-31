import QtQuick
import qs

Rectangle {
    id: control
    required property bool powered
    required property bool selected
    signal toggled()
    width: 56; height: 36; radius: 18
    color: "transparent"
    border.width: 2
    border.color: selected && enabled ? Theme.accent : hover.hovered ? Theme.secondary : "transparent"
    Rectangle {
        anchors.centerIn: parent
        width: 44; height: 24; radius: 12
        opacity: control.enabled ? 1 : 0.45
        color: control.powered ? Theme.accent : Theme.separator
        Rectangle {
            x: control.powered ? 23 : 3; y: 3
            width: 18; height: 18; radius: 9
            color: control.powered ? Theme.accentText : Theme.text
            Behavior on x { NumberAnimation { duration: Motion.hover } }
        }
    }
    HoverHandler { cursorShape: Qt.PointingHandCursor }
    TapHandler { onTapped: control.toggled() }
}
