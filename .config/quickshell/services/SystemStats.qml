pragma Singleton
import QtQuick
import Quickshell

Singleton {
    id: stats
    property var snapshot: ({})
    property int cpu: 0
    readonly property int ram: percentUsed(snapshot.mem, snapshot.available)
    readonly property int swap: percentUsed(snapshot.swap, snapshot.free)
    readonly property real temperature: (snapshot.temp ?? 0) / 1000
    readonly property int capacity: snapshot.capacity ?? -1
    readonly property string status: snapshot.status ?? "Unknown"

    function percentUsed(total, free) {
        return total ? Math.round(100 * (total - free) / total) : 0
    }

    Poll {
        interval: 2000
        command: ["bash", Quickshell.shellPath("services/stats.sh")]
        onSample: output => {
            if (!output) return
            const next = JSON.parse(output)
            const elapsed = next.total - stats.snapshot.total
            if (elapsed > 0)
                stats.cpu = Math.round(100 * (next.busy - stats.snapshot.busy) / elapsed)
            stats.snapshot = next
        }
    }
}
