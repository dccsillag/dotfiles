import QtQuick
import qs

// A hit target separate from layout. Both windows draw its light in strip coordinates.
MouseArea {
    required property Component panel
    required property int alignment
    required property real panelWidth
    property real expansion: 0

    hoverEnabled: true
    cursorShape: Qt.PointingHandCursor
    acceptedButtons: Qt.LeftButton

    property real feedback: !containsMouse ? 0 : pressed ? Theme.pressLight : Theme.hoverLight
    Behavior on feedback {
        NumberAnimation { duration: Motion.hover; easing.type: Motion.revealCurve }
    }

    // One ellipse from hover through fully open. The minimum spread keeps the
    // light visible beside the opaque workspace badge, even for short names.
    readonly property real intensity: feedback + (1 - feedback) * expansion
    readonly property real aspect: alignment === Qt.AlignLeft ? 1.33 : alignment === Qt.AlignRight ? 1.12 : 1.25
    readonly property real lightX: x + width / 2
    readonly property real lightY: y + height / 2
    readonly property real radius: {
        const compact = Math.max(width * 0.85, height * 4) / aspect
        // The center light fans out on both sides, unlike the edge panels.
        const spread = alignment === Qt.AlignHCenter ? 0.6 : 0.91
        return compact + (panelWidth * spread - compact) * expansion
    }

    signal lightChanged()
    onIntensityChanged: lightChanged()
    onRadiusChanged: if (intensity) lightChanged()
    onLightXChanged: if (intensity) lightChanged()
    onLightYChanged: if (intensity) lightChanged()

    function illuminate(ctx, offsetX, offsetY) {
        if (!intensity || !radius) return
        ctx.save()
        ctx.clip()
        ctx.translate(lightX - offsetX, lightY - offsetY)
        ctx.scale(aspect, 1)
        const light = ctx.createRadialGradient(0, 0, 0, 0, 0, radius)
        light.addColorStop(0, Theme.lightCenter)
        light.addColorStop(0.42, Theme.lightMiddle)
        light.addColorStop(0.74, Theme.lightEdge)
        light.addColorStop(1, Theme.background)
        ctx.globalAlpha = intensity
        ctx.fillStyle = light
        ctx.fillRect(-radius, -radius, 2 * radius, 2 * radius)
        ctx.restore()
    }
}
