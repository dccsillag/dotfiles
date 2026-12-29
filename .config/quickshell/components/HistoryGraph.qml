import QtQuick
import qs
import qs.services

Canvas {
    id: graph
    required property string metric
    property string secondMetric: ""
    property real ceiling: 100
    property color lineColor: Theme.neutral
    property color secondColor: Theme.secondary
    required property var samples
    required property int windowMs
    onSamplesChanged: requestPaint()
    onWindowMsChanged: requestPaint()
    onCeilingChanged: requestPaint()

    onPaint: {
        const ctx = getContext("2d")
        ctx.reset()
        const bottom = height - 2
        ctx.fillStyle = Theme.separator
        ctx.fillRect(0, bottom, width, 1)
        if (!samples.length) return
        const end = samples[samples.length - 1].time

        function timeX(time) {
            return 2 + (width - 4) * (1 - (end - time) / windowMs)
        }
        function valueY(value) {
            return bottom - (bottom - 2) * Math.max(0, Math.min(1, value / ceiling))
        }

        if (metric === "cpu") {
            // Stroke all logical CPUs once so overlapping lines stay subdued.
            ctx.beginPath()
            ctx.strokeStyle = Qt.rgba(lineColor.r, lineColor.g, lineColor.b, 0.16)
            ctx.lineWidth = 1
            for (let i = 1; i < samples.length; ++i) {
                const prev = samples[i - 1], point = samples[i]
                if (point.time - prev.time > 3 * SystemStats.sampleMs) continue
                const x0 = timeX(prev.time), x1 = timeX(point.time)
                for (const id in point.cores) {
                    const a = prev.cores[id], b = point.cores[id]
                    if (a == null || b == null) continue
                    ctx.moveTo(x0, valueY(a))
                    ctx.lineTo(x1, valueY(b))
                }
            }
            ctx.stroke()
        }

        function trace(key, ink) {
            const fill = ctx.createLinearGradient(0, 0, 0, bottom)
            fill.addColorStop(0, Qt.rgba(ink.r, ink.g, ink.b, 0.22))
            fill.addColorStop(1, Qt.rgba(ink.r, ink.g, ink.b, 0.02))
            ctx.strokeStyle = ink
            ctx.lineWidth = 1.6
            ctx.lineJoin = "round"
            let start = -1, x, y
            for (let i = 0; i < samples.length; ++i) {
                const point = samples[i]
                if (point[key] == null) continue
                x = timeX(point.time)
                y = valueY(point[key])
                if (start < 0) {
                    start = x
                    ctx.beginPath()
                    ctx.moveTo(x, y)
                } else {
                    ctx.lineTo(x, y)
                }
                // Don't draw a line through a missing reading or a suspended session.
                const next = samples[i + 1]
                if (next && next[key] != null && next.time - point.time <= 3 * SystemStats.sampleMs) continue
                ctx.stroke()
                ctx.lineTo(x, bottom)
                ctx.lineTo(start, bottom)
                ctx.closePath()
                ctx.fillStyle = fill
                ctx.fill()
                ctx.beginPath()
                ctx.arc(x, y, 2, 0, 2 * Math.PI)
                ctx.fillStyle = ink
                ctx.fill()
                start = -1
            }
        }
        trace(metric, lineColor)
        if (secondMetric) trace(secondMetric, secondColor)
    }
}
