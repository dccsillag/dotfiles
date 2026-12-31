pragma Singleton
import QtQuick
import Quickshell

Singleton {
    // Durations in milliseconds; no animation runs between state changes.
    readonly property int hover: 120
    readonly property int panelOpen: 220
    readonly property int panelClose: 160
    readonly property int panelContentDelay: 40
    readonly property int panelContentFade: 160
    readonly property int historyToastFade: 220
    readonly property int sensor: 450
    readonly property int battery: 250
    readonly property int osdOpen: 80
    readonly property int osdClose: 160
    readonly property int osdLevel: 90
    readonly property int osdPulse: 1000
    readonly property int reveal: 200
    readonly property int workspace: 180
    readonly property int workspaceTravel: 18
    readonly property int workspaceCurve: Easing.InOutQuad
    readonly property int slide: 4
    readonly property int colorCurve: Easing.InOutQuad
    readonly property int revealCurve: Easing.OutCubic
}
