import QtQuick
import qs

Item {
    id: row
    required property string label
    required property string value
    property string note: ""
    property bool heading: false
    property bool valueFirst: false
    property alias valueFormat: reading.textFormat
    width: parent.width
    height: heading ? 28 : 22

    PanelText {
        id: caption
        x: row.valueFirst ? row.width - width : 0
        height: 22
        text: row.label
        color: row.heading ? Theme.text : Theme.secondary
        font.bold: row.heading
    }
    PanelText {
        id: reading
        x: row.valueFirst ? 0 : row.width - width
        height: 22
        width: Math.min(implicitWidth, row.width - caption.width - 16
                        - (row.note && !row.valueFirst ? detail.implicitWidth + 8 : 0))
        text: row.value
    }
    PanelText {
        id: detail
        x: row.valueFirst ? reading.width + 6 : reading.x - width - 8
        width: Math.min(implicitWidth, row.width - caption.width - reading.width - 12)
        height: 22
        text: row.note
        color: Theme.secondary
    }
}
