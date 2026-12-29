import QtQuick
import qs

Rectangle {
    id: cap
    property alias text: label.text
    property bool highlighted: false
    implicitWidth: Math.max(24, label.implicitWidth + 14)
    implicitHeight: 24
    radius: 5
    color: Qt.alpha(Theme.text, highlighted ? 0.1 : 0.055)
    PanelText {
        id: label
        anchors.centerIn: parent
        font.family: "monospace"
        font.pixelSize: Theme.small
        color: cap.highlighted ? Theme.text : Theme.secondary
    }
}
