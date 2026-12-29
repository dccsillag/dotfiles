import QtQuick
import QtQuick.Controls
import qs

ScrollBar {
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
