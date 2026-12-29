import QtQuick
import qs

// Inactive pages finish their exit without intercepting clicks. Reversing
// direction mid-transition resumes from the current position.
Item {
    id: pane
    required property bool current
    property bool nested: false
    anchors.fill: parent
    enabled: current
    visible: opacity > 0
    opacity: current ? 1 : 0
    transform: Translate { x: (pane.nested ? 1 : -1) * Motion.workspaceTravel * (1 - pane.opacity) }
    Behavior on opacity {
        NumberAnimation { duration: Motion.workspace; easing.type: Motion.workspaceCurve }
    }
}
