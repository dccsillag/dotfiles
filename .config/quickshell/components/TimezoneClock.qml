import QtQuick
import qs

Column {
    id: clock
    required property string location
    required property string dateText
    required property string timeText
    spacing: 8

    PanelText {
        width: clock.width
        horizontalAlignment: Text.AlignHCenter
        font.pixelSize: 22
        text: clock.location
    }
    PanelText {
        width: clock.width
        horizontalAlignment: Text.AlignHCenter
        color: Theme.secondary
        text: clock.dateText
    }
    PanelText {
        width: clock.width
        horizontalAlignment: Text.AlignHCenter
        color: Theme.emphasis
        font.pixelSize: 30
        font.bold: true
        text: clock.timeText
    }
}
