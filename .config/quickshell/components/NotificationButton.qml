import QtQuick
import qs

Rectangle {
    id: button
    property alias text: label.text
    property bool selected: false
    property bool quiet: false
    property bool actionButton: false
    signal clicked()

    implicitWidth: label.implicitWidth + 24
    implicitHeight: actionButton ? 36 : 32
    radius: quiet ? height / 2 : Theme.innerRadius
    color: {
        if (mouse.pressed) return Qt.alpha(Theme.emphasis, 0.2)
        if (actionButton) return Qt.alpha(Theme.emphasis, selected ? 0.16 : mouse.containsMouse ? 0.11 : 0.06)
        return Qt.alpha(Theme.emphasis, mouse.containsMouse ? 0.14 : selected ? 0.18 : quiet ? 0 : 0.07)
    }
    opacity: enabled ? 1 : 0.5
    Behavior on color { ColorAnimation { duration: Motion.hover } }

    PanelText {
        id: label
        anchors.fill: parent
        anchors.leftMargin: button.actionButton ? 12 : 0
        anchors.rightMargin: anchors.leftMargin
        horizontalAlignment: Text.AlignHCenter
        font.pixelSize: button.quiet ? 20 : button.actionButton ? Theme.small : Theme.small - 1
        font.weight: button.quiet ? Font.Normal : Font.DemiBold
        color: mouse.containsMouse || button.selected ? Theme.emphasis
            : button.quiet ? Theme.secondary : Theme.text
    }
    MouseArea {
        id: mouse
        anchors.fill: parent
        hoverEnabled: true
        cursorShape: Qt.PointingHandCursor
        onClicked: button.clicked()
    }
}
