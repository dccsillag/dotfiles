pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import qs
import qs.services

// On X11 another PanelWindow is a dock, even if it reserves no space. Use a
// non-grabbing popup so showing/hiding cards doesn't change the dock layout.
PopupWindow {
    id: stack
    required property bool obscured
    readonly property int gutter: 12
    readonly property int gap: 10
    anchor.rect.x: Math.round((anchor.window.width - implicitWidth) / 2)
    anchor.rect.y: anchor.window.height + Theme.marginY - gutter
    grabFocus: false
    color: "transparent"
    visible: !obscured && Notifications.toasts.length > 0
    implicitWidth: Math.min(400, anchor.window.width - 2 * Theme.marginX) + 2 * gutter
    implicitHeight: Math.min(view.contentHeight, anchor.window.screen.height - anchor.rect.y)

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
                        NumberAnimation { target: card; property: "opacity"; to: 0; duration: Motion.hover }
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
                        y: -Math.round(2 * Motion.slide * (1 - opacity))
                        height: implicitHeight
                        Behavior on height {
                            enabled: slot.extent === 1 && slot.enabled
                            NumberAnimation { duration: Motion.reveal; easing.type: Motion.revealCurve }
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
