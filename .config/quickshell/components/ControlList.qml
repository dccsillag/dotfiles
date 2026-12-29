import QtQuick
import QtQuick.Controls
import qs

ListView {
    id: view
    required property string emptyTitle
    required property string emptyIcon
    property string emptyDetail: ""
    // Reserve the thumb's space even when it is hidden, so rows stay aligned.
    readonly property real rowWidth: width - Theme.controlGutter
    clip: true
    spacing: 6
    boundsBehavior: Flickable.StopAtBounds
    ScrollBar.vertical: ControlScrollBar {}
    ListWheel { viewport: view }
    ControlEmpty {
        parent: view
        anchors.fill: parent
        visible: !view.count
        icon: view.emptyIcon
        title: view.emptyTitle
        detail: view.emptyDetail
    }
}
