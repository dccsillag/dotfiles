pragma ComponentBehavior: Bound
import QtQuick
import qs
import qs.components
import qs.services

Column {
    id: panel
    width: 560
    topPadding: 24
    bottomPadding: 8
    spacing: 18
    readonly property var dataNow: SystemStats.snapshot
    readonly property var latest: SystemStats.latest

    readonly property var windows: [
        { seconds: SystemStats.historyMs / 1000, tick: 300 },
        { seconds: 600, tick: 120 },
        { seconds: 300, tick: 60 },
        { seconds: 120, tick: 30 },
        { seconds: 60, tick: 20 },
        { seconds: 30, tick: 10 }
    ]
    readonly property int defaultZoom: windows.findIndex(window => window.seconds === 300)
    property int zoom: defaultZoom
    readonly property var interval: windows[zoom]
    readonly property int divisions: interval.seconds / interval.tick
    readonly property var visibleSamples: {
        const start = latest.time - interval.seconds * 1000
        return SystemStats.history.filter(point => point.time >= start)
    }

    Keys.onPressed: event => {
        if (event.modifiers & (Qt.ControlModifier | Qt.AltModifier | Qt.MetaModifier)) return
        if (event.key === Qt.Key_Equal)
            zoom = defaultZoom
        else if (event.key === Qt.Key_Plus)
            zoom = Math.min(zoom + 1, windows.length - 1)
        else if (event.key === Qt.Key_Minus)
            zoom = Math.max(zoom - 1, 0)
        else return
        event.accepted = true
    }

    function tickLabel(index) {
        const seconds = (divisions - index) * interval.tick
        if (!seconds) return "Now"
        const label = seconds % 60 ? seconds + " s" : seconds / 60 + " min"
        return index === 0 ? label + " ago" : label
    }

    function gib(kib) {
        return (kib / 1048576).toFixed(1)
    }

    function memory(used, total) {
        // Figure spaces keep both slashes aligned when the totals differ in length.
        const digits = gib(Math.max(dataNow.mem, dataNow.swap)).length
        return gib(used) + " / " + gib(total).padStart(digits, "\u2007") + " GiB"
    }

    function rate(bytes) {
        if (bytes == null) return "—"
        const units = ["B/s", "KiB/s", "MiB/s", "GiB/s"]
        let unit = 0
        while (bytes >= 1024 && unit < units.length - 1) {
            bytes /= 1024
            ++unit
        }
        return bytes.toFixed(unit && bytes < 100 ? 1 : 0) + " " + units[unit]
    }

    // Share one scale for both directions, in powers of two to limit rescaling.
    readonly property real networkMax: {
        let limit = 1024
        for (const p of visibleSamples) {
            while (limit < Math.max(p.down ?? 0, p.up ?? 0)) limit *= 2
        }
        return limit
    }

    component Resource: Column {
        id: resource
        required property string label
        required property string value
        property string detail: ""
        property color valueColor: Theme.emphasis
        property color detailColor: Theme.secondary
        required property string metric
        property alias secondMetric: graph.secondMetric
        property alias ceiling: graph.ceiling
        property alias lineColor: graph.lineColor
        width: panel.width
        spacing: 8

        Item {
            width: resource.width
            height: 24
            PanelText {
                height: parent.height
                text: resource.label
                font.bold: true
            }
            Row {
                height: parent.height
                anchors.right: parent.right
                spacing: 18
                PanelText {
                    height: parent.height
                    text: resource.detail
                    color: resource.detailColor
                    font.features: { "tnum": 1 }
                }
                PanelText {
                    height: parent.height
                    width: Math.max(implicitWidth, 48)
                    horizontalAlignment: Text.AlignRight
                    text: resource.value
                    color: resource.valueColor
                    font.bold: true
                }
            }
        }
        HistoryGraph {
            id: graph
            metric: resource.metric
            samples: panel.visibleSamples
            windowMs: panel.interval.seconds * 1000
            width: resource.width
            height: 62
        }
    }

    Resource {
        label: "CPU"
        metric: "cpu"
        value: panel.latest.cpu == null ? "—" : SystemStats.cpu + "%"
    }
    Resource {
        readonly property var gpu: SystemStats.gpu
        visible: SystemStats.hasGpu
        label: "GPU"
        metric: "gpu"
        detail: gpu.load == null ? "" : panel.memory(gpu.usedMiB * 1024, gpu.totalMiB * 1024)
        value: gpu.state === "asleep" ? "Asleep" : gpu.load == null ? "—" : gpu.load + "%"
    }
    Resource {
        label: "Memory"
        metric: "ram"
        detail: panel.dataNow.mem ? panel.memory(panel.dataNow.mem - panel.dataNow.available, panel.dataNow.mem) : ""
        value: panel.dataNow.mem ? SystemStats.ram + "%" : "—"
    }
    Resource {
        label: "Swap"
        metric: "swap"
        detail: panel.dataNow.swap ? panel.memory(panel.dataNow.swap - panel.dataNow.free, panel.dataNow.swap) : ""
        value: panel.dataNow.swap ? SystemStats.swap + "%" : panel.dataNow.swap === 0 ? "Disabled" : "—"
    }
    Resource {
        label: "Temperature"
        metric: "temp"
        value: panel.latest.temp == null ? "—" : Math.round(panel.latest.temp) + " °C"
    }
    Resource {
        label: "Network"
        metric: "down"
        secondMetric: "up"
        ceiling: panel.networkMax
        lineColor: Theme.accent
        detailColor: Theme.accent
        detail: "↓  " + panel.rate(panel.latest.down)
        valueColor: Theme.secondary
        value: "↑  " + panel.rate(panel.latest.up)
    }
    Item {
        width: panel.width
        height: 18
        Repeater {
            model: panel.divisions + 1
            delegate: PanelText {
                required property int index
                x: Math.max(0, Math.min(panel.width - width, panel.width * index / panel.divisions - width / 2))
                font.pixelSize: Theme.small
                color: Theme.inactive
                text: panel.tickLabel(index)
            }
        }
    }
}
