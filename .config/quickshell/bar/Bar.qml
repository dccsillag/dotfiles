pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import Quickshell.Io
import qs
import qs.components
import qs.panels
import qs.services

PanelWindow {
    anchors { top: true; left: true; right: true }
    implicitHeight: 48 + 2 * Theme.marginY
    exclusiveZone: 49 // XMonad adds its own gaps below the strut.
    color: "transparent"

    // Cache the resting bar and its blur independently of the animated light.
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

    Canvas {
        id: backdrop
        anchors.fill: parent
        readonly property var sections: [systemTarget, clockTarget, workspaceTarget]
        visible: sections.some(section => section.intensity > 0)
        onPaint: {
            const ctx = getContext("2d")
            ctx.reset()
            // Straighten only the outer corner that continues into the panel.
            const l = Theme.marginX, r = width - l, t = Theme.marginY, b = height - t
            const radius = Theme.radius
            const left = details.expansion > 0 && details.left
            const right = details.expansion > 0 && details.right
            if (left || right) {
                ctx.fillStyle = Theme.background
                ctx.fillRect(left ? l : r - radius, b - radius, radius, radius)
            }
            ctx.beginPath()
            ctx.moveTo(l + radius, t)
            ctx.arcTo(r, t, r, b, radius)
            ctx.arcTo(r, b, l, b, right ? 0 : radius)
            ctx.arcTo(l, b, l, t, left ? 0 : radius)
            ctx.arcTo(l, t, r, t, radius)
            ctx.closePath()
            for (const section of sections) section.illuminate(ctx, -strip.x, -strip.y)
        }
    }

    Item {
        id: strip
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
            AiUsage { id: aiUsage; height: parent.height }
        }

        Row {
            id: centerGroup
            // Center only the clock and battery. Indicators sit outside on either side.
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

        RevealText {
            id: dnd
            anchors.right: centerGroup.left
            anchors.rightMargin: centerGroup.spacing
            y: centerGroup.y
            height: centerGroup.height

            BarIcon {
                height: parent.height
                text: ""
                color: Theme.medium
            }
            Poll {
                interval: 1000
                command: ["dunstctl", "is-paused"]
                onSample: output => dnd.shown = output === "true"
            }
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

        DetailPanel {
            id: details
            parent: strip
            y: strip.height + Theme.padding
            // The menu is unloaded on close. Retain only its binding until Qt
            // releases the popup's keyboard grab, then send it to XMonad.
            property string pendingBinding: ""
            closeDuration: pendingBinding ? 0 : Motion.panelClose
            onClosed: {
                chords.prefixed = false
                const binding = pendingBinding
                pendingBinding = ""
                if (binding) Qt.callLater(() => {
                    if (!details.visible) XMonad.execute(binding)
                })
            }

            // Mirror XMonad's M-q submap only while Qt has the popup keyboard grab.
            Item {
                id: chords
                focus: true
                property bool prefixed: false
                readonly property int mod: Qt.MetaModifier // XMonad mod4Mask (Super)

                // Unhandled keys (including Super chords) fall through to this item.
                Keys.forwardTo: details.panelItem ? [details.panelItem] : []
                Keys.onPressed: event => {
                    // Allow releasing and pressing the modifier again between strokes.
                    if (event.isAutoRepeat || event.key === Qt.Key_Meta || event.key === Qt.Key_Alt
                            || event.key === Qt.Key_Super_L || event.key === Qt.Key_Super_R) return
                    if (event.modifiers === mod && event.key === Qt.Key_Q) {
                        prefixed = true
                        event.accepted = true
                        return
                    }
                    if (!prefixed) return
                    prefixed = false
                    if (event.modifiers !== mod) return
                    switch (event.key) {
                    case Qt.Key_S: details.toggleSection(systemTarget); break
                    case Qt.Key_W: details.toggleSection(workspaceTarget); break
                    case Qt.Key_Space: details.toggleSection(clockTarget); break
                    default: return
                    }
                    event.accepted = true
                }
            }
        }

        IpcHandler {
            target: "panels"

            function system(): void { details.toggleSection(systemTarget) }
            function clock(): void { details.toggleSection(clockTarget) }
            function workspaces(): void { details.toggleSection(workspaceTarget) }
            function close(): void { details.dismiss() }
        }

        component Section: InteractiveSection {
            id: section
            property bool wasActive: false
            panelWidth: details.panelWidth
            anchors.verticalCenter: parent.verticalCenter
            height: centerGroup.height
            expansion: details.trigger === section ? details.expansion : 0
            onLightChanged: backdrop.requestPaint()
            // Qt may dismiss a window popup on press, before the click is delivered.
            onPressed: wasActive = details.visible && details.trigger === section
            onClicked: wasActive ? details.dismiss() : details.toggleSection(section)
        }

        Section {
            id: systemTarget
            alignment: Qt.AlignLeft
            panel: Component {
                SystemPanel {
                    quota: aiUsage.quota
                    availableWidth: strip.width - details.gutter
                }
            }
            // Both ends of the row already include icon padding.
            readonly property real outset: Theme.groupPadding - Theme.iconPadding
            anchors.left: leftGroup.left
            anchors.right: leftGroup.right
            anchors.leftMargin: leftGroup.leftPadding - outset
            anchors.rightMargin: -outset
        }
        Section {
            id: clockTarget
            alignment: Qt.AlignHCenter
            panel: Component {
                ClockPanel { availableWidth: strip.width - 2 * details.gutter }
            }
            anchors.left: centerGroup.left
            anchors.right: centerGroup.right
            // Stop halfway across the gaps to adjacent indicators.
            anchors.leftMargin: dnd.visible ? -centerGroup.spacing / 2 : -Theme.groupPadding
            anchors.rightMargin: battery.visible ? -centerGroup.spacing / 2 : -Theme.groupPadding
        }
        Section {
            id: workspaceTarget
            alignment: Qt.AlignRight
            panel: Component {
                WorkspacePanel {
                    // XMonad parks hidden named scratchpads on NSP.
                    entries: workspace.entries.filter(entry => entry.name !== "NSP")
                    onActionRequested: binding => {
                        if (details.pendingBinding) return
                        details.pendingBinding = binding
                        details.dismiss()
                    }
                    onChosen: desktop => {
                        details.dismiss()
                        Quickshell.execDetached(["wmctrl", "-s", String(desktop)])
                    }
                }
            }
            x: workspace.x
            width: workspace.width
            height: workspace.height
        }
    }
}
