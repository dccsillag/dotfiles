pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components

Item {
    id: panel
    required property var quota
    required property real availableWidth
    required property real availableHeight
    implicitWidth: Math.ceil(content.implicitWidth * content.scale)
    implicitHeight: Math.ceil(content.implicitHeight * content.scale)
    Keys.forwardTo: [processes, graphs]

    Row {
        id: content
        spacing: Theme.panelPadding
        transformOrigin: Item.TopLeft
        scale: Math.min(1, (panel.availableWidth - 2 * Theme.panelPadding) / implicitWidth,
                        (panel.availableHeight - Theme.panelPadding / 2) / implicitHeight)

        SystemGraphs { id: graphs }
        Rectangle {
            y: graphs.topPadding
            width: 1
            height: graphs.implicitHeight - graphs.topPadding - graphs.bottomPadding
            color: Theme.separator
        }
        Column {
            width: 400
            topPadding: graphs.topPadding
            spacing: 24
            QuotaSummary { width: parent.width; quota: panel.quota }
            Connectivity { width: parent.width }
            Rectangle { width: parent.width; height: 1; color: Theme.separator }
            ProcessTable {
                id: processes
                width: parent.width
                height: Math.max(0, graphs.implicitHeight - graphs.bottomPadding - y)
            }
        }
    }
}
