pragma Singleton
import QtQuick
import Quickshell

Singleton {
    id: stats
    property var snapshot: ({})
    readonly property int historyMs: 15 * 60 * 1000
    readonly property int sampleMs: 2000
    property var history: []
    readonly property var latest: history[history.length - 1] ?? {}
    readonly property int cpu: Math.round(latest.cpu ?? 0)
    property var gpuSample: ({ state: "absent" })
    readonly property bool hasGpu: gpuSample.state !== "absent"
    readonly property var gpu: gpuAt(latest.time ?? Date.now())
    readonly property int ram: percentUsed(snapshot.mem, snapshot.available)
    readonly property int swap: percentUsed(snapshot.swap, snapshot.free)
    readonly property real temperature: (snapshot.temp ?? 0) / 1000
    readonly property int capacity: snapshot.capacity ?? -1
    readonly property string status: snapshot.status ?? "Unknown"

    // The independent poll can finish on either side of a system snapshot.
    function gpuAt(now) {
        return now - gpuSample.time < 1.5 * sampleMs ? gpuSample : { state: "unavailable" }
    }

    function percentUsed(total, free) {
        return total ? Math.round(100 * (total - free) / total) : 0
    }

    function cpuLoad(previous, next) {
        if (!previous) return null
        const ticks = next.total - previous.total
        const busy = next.busy - previous.busy
        return ticks > 0 && busy >= 0 ? 100 * busy / ticks : null
    }

    function record(next, now) {
        const elapsed = now - latest.time
        const continuous = elapsed > 0 && elapsed <= 3 * sampleMs
        const linked = continuous && next.links && next.links === snapshot.links
        const cores = {}
        if (continuous) {
            for (const id in next.cores)
                cores[id] = cpuLoad(snapshot.cores?.[id], next.cores[id])
        }
        const point = {
            time: now,
            cpu: continuous ? cpuLoad(snapshot, next) : null,
            cores: cores,
            gpu: gpuAt(now).load ?? null,
            ram: next.mem ? 100 * (next.mem - next.available) / next.mem : null,
            swap: next.swap ? 100 * (next.swap - next.free) / next.swap : null,
            temp: next.temp == null ? null : next.temp / 1000,
            down: linked && next.rx >= snapshot.rx ? 1000 * (next.rx - snapshot.rx) / elapsed : null,
            up: linked && next.tx >= snapshot.tx ? 1000 * (next.tx - snapshot.tx) / elapsed : null
        }
        snapshot = next
        // Keep actual timestamps so sleep and missed polls don't compress the time axis.
        const kept = history.filter(p => p.time >= now - historyMs && p.time < now)
        kept.push(point)
        history = kept
    }

    Poll {
        interval: stats.sampleMs
        command: ["bash", Quickshell.shellPath("services/gpu.sh")]
        onSample: output => {
            const sample = output ? JSON.parse(output) : { state: "unavailable" }
            sample.time = Date.now()
            stats.gpuSample = sample
        }
    }

    Poll {
        interval: stats.sampleMs
        command: ["bash", Quickshell.shellPath("services/stats.sh")]
        onSample: output => {
            if (output) stats.record(JSON.parse(output), Date.now())
        }
    }
}
