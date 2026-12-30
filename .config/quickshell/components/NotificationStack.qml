pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import qs
import qs.services

// On X11 another PanelWindow is a dock, even if it reserves no space. Use a
// non-grabbing popup so showing/hiding cards doesn't change the dock layout.
PopupWindow {
    id: stack
    required property rect panelBounds
    readonly property int gutter: 12
    readonly property int gap: 10
    // Keep toasts centered unless the panel needs that space. Prefer the
    // wider side, falling below the panel on narrow screens.
    readonly property int centerX: Math.round((anchor.window.width - implicitWidth) / 2)
    readonly property int panelRight: panelBounds.x + panelBounds.width
    readonly property bool useRight: anchor.window.width - panelRight >= panelBounds.x
    readonly property int sideWidth: Math.max(panelBounds.x, anchor.window.width - panelRight)
    readonly property bool below: panelBounds.width > 0 && sideWidth < 300 + 2 * gutter
    anchor.rect.x: below ? centerX : useRight ? Math.max(centerX, panelRight)
                                             : Math.min(centerX, panelBounds.x - implicitWidth)
    anchor.rect.y: below ? panelBounds.y + panelBounds.height : anchor.window.height + Theme.marginY - gutter
    grabFocus: false
    color: "transparent"
    visible: Notifications.toasts.length > 0
    implicitWidth: Math.min(450 + 2 * gutter, anchor.window.width - 2 * (Theme.marginX - gutter),
                            below ? anchor.window.width : sideWidth)
    // Reserve each card's full footprint until its exit finishes. Resizing
    // the native X11 window every frame stalls the slide inside it.
    readonly property real reservedHeight: {
        let total = 0
        for (const child of cards.children) total += child.implicitHeight
        return total
    }
    implicitHeight: Math.min(Math.max(0, reservedHeight - gap) + 2 * gutter,
                             Math.max(0, anchor.window.screen.height - anchor.rect.y))

    Flickable {
        id: view
        anchors.fill: parent
        contentHeight: Math.max(0, cards.implicitHeight - stack.gap) + 2 * stack.gutter
        boundsBehavior: Flickable.StopAtBounds
        clip: true
        Column {
            id: cards
            x: stack.gutter; y: stack.gutter
            width: stack.implicitWidth - 2 * stack.gutter
            Repeater {
                model: ScriptModel { values: Notifications.toasts }
                delegate: Item {
                    id: slot
                    required property var modelData
                    required property int index
                    property real extent: 0
                    z: -index
                    width: cards.width
                    implicitHeight: Math.max(card.implicitHeight, card.settledHeight) + stack.gap
                    height: (card.height + stack.gap) * extent
                    enabled: modelData.popup

                    // Keep the card alive until it has faded, then close the gap.
                    // Replacing a notification can reverse its exit in place.
                    ParallelAnimation {
                        running: slot.modelData.popup
                        NumberAnimation { target: card; property: "opacity"; to: 1; duration: Motion.panelContentFade }
                        NumberAnimation {
                            target: slot; property: "extent"; to: 1
                            duration: Motion.reveal; easing.type: Motion.revealCurve
                        }
                    }
                    SequentialAnimation {
                        running: !slot.modelData.popup
                        NumberAnimation {
                            target: card; property: "opacity"; to: 0
                            duration: Notifications.reading ? Motion.historyToastFade : Motion.hover
                            easing.type: Notifications.reading ? Easing.InOutQuad : Easing.Linear
                        }
                        NumberAnimation {
                            target: slot; property: "extent"; to: 0
                            duration: Notifications.toasts.length > 1 ? Motion.panelClose : 0
                            easing.type: Motion.revealCurve
                        }
                        onFinished: Notifications.finishExit(slot.modelData)
                    }

                    NotificationCard {
                        id: card
                        width: slot.width
                        entry: slot.modelData
                        toast: true
                        opacity: 0
                        y: -2 * Motion.slide * (1 - opacity)
                        // Composite text, background and shadow as one moving surface.
                        layer.enabled: true
                        layer.smooth: true
                        layer.sourceRect: Qt.rect(-stack.gutter, -stack.gutter,
                                                  width + 2 * stack.gutter, height + 2 * stack.gutter)
                        height: implicitHeight
                        property real settledHeight: 0
                        onHeightChanged: if (!resize.running) settledHeight = height
                        Behavior on height {
                            enabled: slot.extent === 1 && slot.enabled
                            NumberAnimation {
                                id: resize
                                duration: Motion.reveal; easing.type: Motion.revealCurve
                                onRunningChanged: if (!running) card.settledHeight = card.height
                            }
                        }
                        Canvas {
                            z: -1
                            anchors.fill: parent
                            anchors.margins: -stack.gutter
                            onPaint: {
                                const ctx = getContext("2d")
                                ctx.reset()
                                ctx.shadowColor = "rgba(0,0,0,0.55)"
                                ctx.shadowOffsetY = 3
                                ctx.shadowBlur = 9
                                ctx.roundedRect(stack.gutter, stack.gutter, card.width, card.height,
                                                card.radius, card.radius)
                                ctx.fill()
                            }
                        }
                    }
                }
            }
        }
    }
}
