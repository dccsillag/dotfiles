import QtQuick
import QtQuick.Controls
import qs

// The native popup starts at the bar's lower edge. Keep its window stationary
// during transitions: only the painted silhouette and content clip unfold.
Popup {
    id: popup
    property InteractiveSection trigger: null
    property InteractiveSection pending: null
    readonly property alias panelItem: body.item
    property rect sidebarTab: Qt.rect(0, 0, 0, 0)
    onSidebarTabChanged: surface.requestPaint()
    property real progress: 0
    property int enterDelay: 0
    property int closeDuration: Motion.panelClose
    readonly property real expansion: 1 - Math.pow(1 - progress, 3)
    readonly property bool left: trigger?.alignment === Qt.AlignLeft
    readonly property bool right: trigger?.alignment === Qt.AlignRight
    readonly property int panelWidth: body.implicitWidth + 2 * Theme.panelPadding
    readonly property int gutter: Theme.joinRadius + 18
    readonly property int inset: left ? Theme.marginX : gutter
    Connections {
        target: popup.trigger
        function onLightChanged() { surface.requestPaint() }
    }

    function dismiss() {
        pending = null
        close()
    }

    function toggleSection(section) {
        if (visible) {
            // A second request can arrive during the previous panel's exit.
            pending = (pending ?? trigger) === section ? null : section
            close()
            return
        }
        // On X11 even aboutToShow can arrive after the window has been mapped.
        host.presented = false
        trigger = section
        open()
        // On X11, remapping a reused popup can leave it below XMonad's clients.
        host.nativePopup?.raise()
    }

    onClosed: {
        trigger = null
        if (pending) {
            const next = pending
            pending = null
            Qt.callLater(() => popup.toggleSection(next))
        }
    }

    popupType: Popup.Window
    focus: true
    closePolicy: Popup.CloseOnEscape | Popup.CloseOnPressOutside
    padding: 0
    background: null
    x: {
        // Use implicit dimensions, not the old window width when switching.
        const edge = Theme.marginX + Theme.padding
        if (left) return -edge
        if (right) return parent.width + edge - contentItem.implicitWidth
        return Math.round((parent.width - contentItem.implicitWidth) / 2)
    }

    enter: Transition {
        SequentialAnimation {
            PauseAnimation { duration: popup.enterDelay }
            NumberAnimation { target: popup; property: "progress"; from: 0; to: 1; duration: Motion.panelOpen }
        }
    }
    exit: Transition {
        NumberAnimation { target: popup; property: "progress"; to: 0; duration: popup.closeDuration }
    }

    contentItem: Item {
        id: host
        implicitWidth: popup.inset + popup.panelWidth + (popup.right ? Theme.marginX : popup.gutter)
        implicitHeight: body.implicitHeight + Theme.panelPadding / 2 + popup.gutter

        // X11 can map the popup with an opaque buffer before Qt's first frame.
        // Hide only the native popup, never the bar that hosts us between opens.
        readonly property var nativePopup: popup.parent && Window.window !== popup.parent.Window.window
                                           ? Window.window : null
        property bool presented: false
        Binding {
            target: host.nativePopup
            when: !!host.nativePopup
            property: "opacity"
            value: host.presented ? 1 : 0
        }
        Connections {
            target: host.presented ? null : host.nativePopup
            function onFrameSwapped() { host.presented = true }
        }

        // Blur once at quarter resolution. Move the cached shadow with the
        // unfolding edge instead of convolving a full-size canvas every frame.
        Canvas {
            readonly property int factor: 4
            width: Math.ceil(parent.width / factor)
            height: Math.ceil(parent.height / factor)
            transformOrigin: Item.TopLeft
            scale: factor
            smooth: true
            opacity: popup.expansion
            y: surface.depth - (parent.height - popup.gutter)
            onPaint: {
                const ctx = getContext("2d")
                ctx.reset()
                const radius = Theme.panelRadius / factor
                ctx.shadowColor = "rgba(0,0,0,0.55)"
                ctx.shadowBlur = 16 / factor
                ctx.shadowOffsetY = 5 / factor + 1
                ctx.fillStyle = "black"
                // Inset by one texel so filtering never exposes the black source.
                ctx.roundedRect(popup.inset / factor + 1, -radius, popup.panelWidth / factor - 2,
                                (parent.height - popup.gutter) / factor + radius - 1, radius, radius)
                ctx.fill()
            }
        }
        Canvas {
            id: surface
            anchors.fill: parent
            readonly property int depth: Math.round((height - popup.gutter) * popup.expansion)
            onPaint: {
                const ctx = getContext("2d")
                ctx.reset()
                if (depth <= 0) return
                const l = popup.inset, r = l + popup.panelWidth
                const join = Math.min(depth / 2, Theme.joinRadius * popup.expansion)
                const foot = Math.min(depth / 2, Theme.panelRadius)
                function outline() {
                    ctx.beginPath()
                    ctx.moveTo(l - (popup.left ? 0 : join), 0)
                    if (!popup.left) ctx.arcTo(l, 0, l, depth, join)
                    ctx.arcTo(l, depth, r, depth, foot)
                    ctx.arcTo(r, depth, r, 0, foot)
                    if (!popup.right) ctx.arcTo(r, 0, r + join, 0, join)
                    ctx.lineTo(r + (popup.right ? 0 : join), 0)
                    ctx.closePath()
                }
                outline()
                ctx.fillStyle = Theme.background
                ctx.fill()
                popup.trigger?.illuminate(ctx, popup.x, popup.y)
                const tab = popup.sidebarTab
                if (tab.width > 0 && tab.height > 1) {
                    ctx.save()
                    ctx.clip()
                    const x = l + tab.x + 0.5, edge = x + Math.round(tab.width)
                    const top = Math.round(tab.y) + 0.5
                    const bottom = top + Math.round(tab.height) - 1
                    const radius = Math.min(Theme.radius, top, (bottom - top) / 2)
                    // Close outside the clip so only the edge-to-edge divider is stroked.
                    ctx.beginPath()
                    ctx.moveTo(edge, -1)
                    ctx.arcTo(edge, top, x, top, radius)
                    ctx.arcTo(x, top, x, bottom, radius)
                    ctx.arcTo(x, bottom, edge, bottom, radius)
                    ctx.arcTo(edge, bottom, edge, height, radius)
                    ctx.lineTo(edge, height + 1)
                    ctx.lineTo(-1, height + 1)
                    ctx.lineTo(-1, -1)
                    ctx.closePath()
                    // Preserve the shell's existing illumination under the tint.
                    ctx.fillStyle = Qt.alpha("black", 0.08)
                    ctx.fill()
                    ctx.strokeStyle = Theme.separator
                    ctx.lineWidth = 1
                    ctx.stroke()
                    ctx.restore()
                    outline() // Outside-click detection uses the popup path.
                }
            }
        }
        // Qt considers the transparent shadow gutter part of the window.
        TapHandler {
            onTapped: point => {
                const pos = point.position
                if (!surface.getContext("2d").isPointInPath(pos.x, pos.y)) popup.close()
            }
        }
        Item {
            x: popup.inset + Theme.panelPadding
            width: body.implicitWidth
            height: surface.depth
            clip: true
            opacity: Math.max(0, Math.min(1, (popup.progress * Motion.panelOpen - Motion.panelContentDelay)
                                             / Motion.panelContentFade))
            Loader {
                id: body
                sourceComponent: popup.trigger ? popup.trigger.panel : null
            }
        }
    }
}
