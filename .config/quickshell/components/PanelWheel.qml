import QtQuick

MouseArea {
    id: area
    anchors.fill: parent
    acceptedButtons: Qt.NoButton
    z: 10
    signal scroll(real pixels, real angle)
    onWheel: event => scroll(event.pixelDelta.y, event.angleDelta.y)

    // Popup.Window grabs the pointer on its parent window. On X11 wheel
    // events can land there, below the bar, instead of in the popup scene.
    readonly property var popupWindow: Window.window
    MouseArea {
        id: relay
        parent: area.popupWindow?.transientParent?.contentItem ?? null
        visible: !!parent && area.visible && area.enabled
        acceptedButtons: Qt.NoButton
        x: area.popupWindow ? area.popupWindow.x - (Window.window?.x ?? 0) : 0
        y: area.popupWindow ? area.popupWindow.y - (Window.window?.y ?? 0) : 0
        width: area.popupWindow?.width ?? 0
        height: area.popupWindow?.height ?? 0
        onWheel: event => {
            const globalPos = relay.mapToGlobal(event.x, event.y)
            event.accepted = area.contains(area.mapFromGlobal(globalPos.x, globalPos.y))
            if (event.accepted) area.scroll(event.pixelDelta.y, event.angleDelta.y)
        }
    }
}
