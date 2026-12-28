import QtQuick
import qs
import qs.components

Column {
    id: panel
    required property var entries
    width: 384 - 2 * Theme.panelPadding
    PanelText { text: "Workspaces"; font.bold: true; height: 64; topPadding: 4 }
    ListView {
        width: panel.width
        height: Math.min(count, 10) * Theme.panelRow
        clip: true
        model: panel.entries
        boundsBehavior: Flickable.StopAtBounds
        delegate: PanelText {
            required property var modelData
            width: ListView.view.width
            height: Theme.panelRow
            text: modelData.name
            color: modelData.active ? Theme.accent : Theme.text
            font.bold: modelData.active
        }
    }
}
