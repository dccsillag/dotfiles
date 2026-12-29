import QtQuick
import QtQuick.Controls
import qs

Slider {
    id: control
    property bool selected: false
    property color fillColor: Theme.accent
    focusPolicy: Qt.NoFocus // The popup forwards keys to the active page.
    implicitHeight: 36
    padding: 8
    from: 0
    to: 100
    stepSize: 1
    snapMode: Slider.SnapAlways
    background: Rectangle {
        x: control.leftPadding
        y: (control.height - height) / 2
        width: control.availableWidth
        height: 4
        radius: 2
        color: Theme.separator
        Rectangle {
            width: parent.width * control.visualPosition
            height: parent.height
            radius: parent.radius
            color: control.fillColor
        }
    }
    handle: Rectangle {
        x: control.leftPadding + control.visualPosition * (control.availableWidth - width)
        y: (control.height - height) / 2
        width: 14; height: 14; radius: 7
        color: control.pressed || control.hovered || control.selected ? Theme.emphasis : control.fillColor
    }
}
