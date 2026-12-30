pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import Quickshell.Io
import qs
import qs.components
import qs.panels
import qs.services

PanelWindow {
    id: barWindow
    anchors { top: true; left: true; right: true }
    implicitHeight: 48 + 2 * Theme.marginY
    exclusiveZone: 49 // XMonad adds its own gaps below the strut.
    color: "transparent"

    NotificationStack {
        anchor.window: barWindow
        // History replaces the toasts. Let them fade where they are.
        panelBounds: details.visible && details.trigger !== notificationTarget
            ? Qt.rect(strip.x + details.x, strip.y + details.y, details.width, details.height)
            : Qt.rect(0, 0, 0, 0)
    }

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
        readonly property var sections: [systemTarget, notificationTarget, clockTarget, workspaceTarget]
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
            // Align the datetime itself with the center panels. Only shift it
            // when the indicators would run into an outer group.
            x: Math.max(leftGroup.width + bell.width + 2 * spacing,
                        Math.min(Math.round((parent.width - clock.width) / 2),
                                 workspace.x - width - privacy.width - spacing))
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

        Row {
            id: bell
            anchors.right: centerGroup.left
            anchors.rightMargin: centerGroup.spacing
            y: centerGroup.y
            height: centerGroup.height

            spacing: 6
            layoutDirection: Qt.RightToLeft
            BarIcon {
                // Use the wider bell's bounds for both states, including the baseline.
                readonly property string mutedBell: ""
                alignmentSample: mutedBell
                width: Math.ceil(ink.width)
                height: parent.height
                text: Notifications.dnd ? mutedBell : ""
                color: Notifications.dnd ? Theme.medium : Notifications.unread ? Theme.emphasis : Theme.secondary
            }
            BarText {
                height: parent.height
                visible: Notifications.unread > 0
                text: Notifications.unread
                color: Theme.text
                font.pixelSize: Theme.small
            }
        }

        Privacy {
            id: privacy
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
            enterDelay: trigger === notificationTarget && Notifications.toasts.length > 0 ? Motion.historyToastFade : 0
            sidebarTab: trigger === workspaceTarget && panelItem ? panelItem.sidebarTab : Qt.rect(0, 0, 0, 0)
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
                    case Qt.Key_N: details.toggleSection(notificationTarget); break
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

        IpcHandler {
            target: "notifications"

            function history(): void { details.toggleSection(notificationTarget) }
            function toggleDnd(): void { Notifications.dnd = !Notifications.dnd }
            function dismiss(): void { Notifications.popups[0]?.dismiss() }
            function dismissAll(): void {
                for (const entry of Notifications.popups) entry.dismiss()
            }
            function invokeDefault(): void { Notifications.popups[0]?.defaultAction?.invoke() }
            function clear(): void { Notifications.clear() }
        }

        component Section: InteractiveSection {
            id: section
            property bool wasActive: false
            signal rightClicked()
            panelWidth: details.panelWidth
            anchors.verticalCenter: parent.verticalCenter
            height: centerGroup.height
            expansion: details.trigger === section ? details.expansion : 0
            onLightChanged: backdrop.requestPaint()
            // Qt may dismiss a window popup on press, before the click is delivered.
            onPressed: wasActive = details.visible && details.trigger === section
            onClicked: mouse => {
                if (mouse.button === Qt.RightButton) section.rightClicked()
                else if (wasActive) details.dismiss()
                else details.toggleSection(section)
            }
        }

        Section {
            id: systemTarget
            alignment: Qt.AlignLeft
            panel: Component {
                SystemPanel {
                    quota: aiUsage.quota
                    availableWidth: strip.width - details.gutter
                    availableHeight: (barWindow.screen?.height ?? 768) - strip.y - details.y - details.gutter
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
            id: notificationTarget
            alignment: Qt.AlignHCenter
            panel: Component {
                NotificationPanel {
                    availableWidth: strip.width - 2 * details.gutter
                    availableHeight: (barWindow.screen?.height ?? 768) - strip.y - details.y - details.gutter
                }
            }
            anchors.left: bell.left
            anchors.right: bell.right
            anchors.leftMargin: -centerGroup.spacing / 2
            anchors.rightMargin: -centerGroup.spacing / 2
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            onRightClicked: Notifications.dnd = !Notifications.dnd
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
            anchors.leftMargin: -centerGroup.spacing / 2
            anchors.rightMargin: battery.visible ? -centerGroup.spacing / 2 : -Theme.groupPadding
        }
        Section {
            id: workspaceTarget
            alignment: Qt.AlignRight
            panel: Component {
                ControlPanel {
                    availableWidth: strip.width - details.gutter
                    availableHeight: (barWindow.screen?.height ?? 768) - strip.y - details.y - details.gutter
                    onActionRequested: binding => {
                        if (details.pendingBinding) return
                        details.pendingBinding = binding
                        details.dismiss()
                    }
                }
            }
            x: workspace.x
            width: workspace.width
            height: workspace.height
        }
    }
}
