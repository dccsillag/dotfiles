import QtQuick
import Quickshell
import qs
import qs.services

PanelWindow {
    anchors { top: true; left: true; right: true }
    implicitHeight: 48 + 2 * Theme.marginY
    exclusiveZone: 49 // XMonad adds its own gaps below the strut.
    color: "transparent"

    // Paint only the static backdrop, not the widgets, into the shadow layer.
    Canvas {
        anchors.fill: parent
        onPaint: {
            const ctx = getContext("2d")
            ctx.reset()
            ctx.shadowColor = "rgba(0,0,0,0.6)"
            ctx.shadowOffsetY = 1
            ctx.shadowBlur = 6
            ctx.fillStyle = Theme.background
            ctx.roundedRect(Theme.marginX, Theme.marginY, width - 2 * Theme.marginX,
                            height - 2 * Theme.marginY, Theme.radius, Theme.radius)
            ctx.fill()
        }
    }

    Item {
        anchors.fill: parent
        anchors.leftMargin: Theme.marginX + Theme.padding
        anchors.rightMargin: anchors.leftMargin
        anchors.topMargin: Theme.marginY + Theme.padding
        anchors.bottomMargin: anchors.topMargin

        Row {
            id: leftGroup
            height: parent.height
            leftPadding: Theme.groupPadding
            spacing: 7

            Sensors { height: parent.height }
            Rectangle {
                width: 1
                height: 16
                anchors.verticalCenter: parent.verticalCenter
                color: Theme.separator
            }
            AiUsage { height: parent.height }
        }

        Row {
            id: centerGroup
            // Center only the clock and battery. Privacy indicators grow to the right.
            x: Math.max(leftGroup.width, Math.min(Math.round((parent.width - width) / 2),
                        workspace.x - width))
            anchors.top: parent.top
            anchors.bottom: parent.bottom
            anchors.margins: 4
            spacing: 16

            BarText {
                id: clock
                height: parent.height
                Poll {
                    interval: 1000
                    command: ["date", "+%a,  %b %d %Y  %H:%M:%S  %Z"]
                    onSample: output => clock.text = output
                }
            }
            Battery { height: parent.height }
        }

        Privacy {
            gap: centerGroup.spacing
            anchors.left: centerGroup.right
            y: centerGroup.y
            height: centerGroup.height
        }

        Workspace {
            id: workspace
            anchors.right: parent.right
            height: parent.height
        }
    }
}
