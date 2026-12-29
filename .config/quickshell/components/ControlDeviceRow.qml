pragma ComponentBehavior: Bound
import QtQuick
import qs

// Keep section labels inside the delegate but outside its hit target. List
// indexes therefore always refer to devices, not intervening headings.
Item {
    id: row
    required property int index
    required property string icon
    required property string title
    property string subtitle: ""
    property string heading: ""
    property string metric: ""
    property color metricColor: Theme.secondary
    property string action: ""
    property bool available: false
    property bool connected: false
    property bool selected: false
    property bool pending: false
    readonly property int header: heading ? sectionTitle.height + (index ? 16 : 0) : 0
    signal activated()

    height: header + Theme.controlRow
    ControlSection {
        id: sectionTitle
        visible: !!row.heading
        y: row.header - height
        text: row.heading
    }
    Rectangle {
        y: row.header; width: row.width; height: Theme.controlRow
        radius: Theme.innerRadius
        color: row.selected ? Theme.controlSelection : hover.hovered ? Theme.lightCenter : "transparent"
        PanelText {
            width: Theme.controlIconWidth; height: parent.height
            horizontalAlignment: Text.AlignHCenter
            font.family: Theme.icons; font.pixelSize: 21
            color: row.connected ? Theme.accent : Theme.secondary
            text: row.icon
        }
        Column {
            x: Theme.controlIconWidth; width: value.x - x - 12
            anchors.verticalCenter: parent.verticalCenter
            spacing: 4
            PanelText {
                width: parent.width
                text: row.title
                wrapMode: Text.WrapAtWordBoundaryOrAnywhere
                maximumLineCount: row.subtitle ? 1 : 2
            }
            PanelText {
                visible: !!text
                width: parent.width
                font.pixelSize: Theme.small; color: Theme.secondary
                text: row.subtitle
            }
        }
        PanelText {
            id: value
            anchors.right: command.left
            anchors.rightMargin: row.action ? 12 : 0
            height: parent.height
            font.pixelSize: Theme.small
            color: row.metricColor
            text: row.metric
        }
        PanelText {
            id: command
            anchors.right: parent.right; anchors.rightMargin: 16
            width: row.action ? Math.max(150, implicitWidth + (row.pending ? 28 : 0)) : 0
            height: parent.height
            horizontalAlignment: Text.AlignRight
            color: hover.hovered ? Theme.accent : row.available || row.pending ? Theme.secondary : Theme.inactive
            text: row.action
            BusySpinner {
                visible: row.pending
                anchors.verticalCenter: parent.verticalCenter
                x: parent.width - parent.implicitWidth - width - 6
            }
        }
        HoverHandler { id: hover; enabled: row.available; cursorShape: Qt.PointingHandCursor }
        TapHandler { enabled: row.available; onTapped: row.activated() }
    }
}
