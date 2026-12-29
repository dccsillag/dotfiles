import QtQuick
import qs

Item {
    id: empty
    required property string icon
    required property string title
    property string detail: ""

    Column {
        anchors.centerIn: parent
        width: Math.min(400, parent.width - 32)
        spacing: 10
        PanelText {
            width: parent.width
            horizontalAlignment: Text.AlignHCenter
            text: empty.icon
            color: Theme.inactive
            font.family: Theme.icons
            font.pixelSize: 36
            bottomPadding: 4
        }
        PanelText {
            width: parent.width
            horizontalAlignment: Text.AlignHCenter
            text: empty.title
            font.bold: true
            wrapMode: Text.WordWrap
        }
        PanelText {
            visible: !!text
            width: parent.width
            horizontalAlignment: Text.AlignHCenter
            text: empty.detail
            color: Theme.secondary
            font.pixelSize: Theme.small
            wrapMode: Text.WordWrap
        }
    }
}
