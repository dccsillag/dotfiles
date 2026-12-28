pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import qs
import qs.components
import qs.services

PanelWindow {
    id: bar
    // The panel controller owns selection; a click alone doesn't latch a highlight.
    property string activeSection: ""
    signal sectionClicked(string name, Item anchor)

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
            Battery { id: battery; height: parent.height }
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

        component Section: InteractiveSection {
            id: section
            required property string name
            anchors.verticalCenter: parent.verticalCenter
            height: centerGroup.height
            active: bar.activeSection === name
            onClicked: bar.sectionClicked(name, section)
        }

        Section {
            name: "system"
            // Both ends of the row already include icon padding.
            readonly property real outset: Theme.groupPadding - Theme.iconPadding
            anchors.left: leftGroup.left
            anchors.right: leftGroup.right
            anchors.leftMargin: leftGroup.leftPadding - outset
            anchors.rightMargin: -outset
        }
        Section {
            name: "clock"
            anchors.left: centerGroup.left
            anchors.right: centerGroup.right
            anchors.leftMargin: -Theme.groupPadding
            // Stop halfway across the gap before the privacy indicators.
            anchors.rightMargin: battery.visible ? -centerGroup.spacing / 2 : -Theme.groupPadding
        }
        Section {
            name: "workspace"
            x: workspace.x
            width: workspace.width
            height: workspace.height
            radius: workspace.radius
            rightRadius: workspace.topRightRadius
            tinted: true
        }
    }
}
