import QtQuick
import Quickshell.Io

// One top instance per open process table. Changing the ranking replaces it.
Process {
    id: sampler
    required property bool byMemory
    readonly property int limit: 30
    property var snapshot: null
    property int cores: 0
    property int total: 0
    property var columns: null
    property var pending: []

    // Ignore personal toprc settings (including Solaris mode). In procps' default
    // Irix mode 100% represents one logical CPU. Count CPUs once, then exec top
    // so closing the panel stops the sampler itself, not just a parent shell.
    command: ["env", "LC_ALL=C", "HOME=/dev/null", "XDG_CONFIG_HOME=/dev/null",
              "COLUMNS=512", "LINES=" + (limit + 10), "bash", "-c",
              "grep -c '^cpu[0-9]' /proc/stat; exec top -b -d 2 -e k -o \"$1\" -w",
              "top", byMemory ? "+RES" : "+%CPU"]
    running: true
    stdout: SplitParser {
        onRead: line => sampler.consume(line.trim())
    }

    // Normally publish on row 30. Also handle short frames without waiting for
    // the next refresh (e.g. fewer visible tasks than the system-wide total).
    property Timer flush: Timer {
        interval: 100
        onTriggered: sampler.publish()
    }

    function publish() {
        flush.stop()
        if (pending.length) snapshot = { total: total, rows: pending }
        pending = []
        columns = null
    }

    function consume(line) {
        if (!line) return
        if (!cores && /^\d+$/.test(line)) {
            cores = Number(line)
            return
        }
        if (line.startsWith("top -")) {
            publish()
            return
        }
        const tasks = /^Tasks:\s*(\d+)/.exec(line)
        if (tasks) {
            total = Number(tasks[1])
            return
        }
        if (line.startsWith("PID ")) {
            const names = line.split(/\s+/)
            const cpu = names.indexOf("%CPU"), res = names.indexOf("RES")
            if (cpu > 0 && res > 0 && names[names.length - 1] === "COMMAND")
                columns = { cpu: cpu, res: res, name: names.length - 1 }
            return
        }
        if (!columns || !/^\d+\s/.test(line)) return
        const fields = line.split(/\s+/)
        if (fields.length <= columns.name) return
        const cpu = Number(fields[columns.cpu])
        pending.push({
            pid: fields[0],
            name: fields.slice(columns.name).join(" "),
            // The first frame has no full sampling interval yet.
            cpu: snapshot && cores && isFinite(cpu) ? (cpu / cores).toFixed(1) + "%" : "—",
            ram: formatMemory(fields[columns.res])
        })
        if (pending.length >= Math.min(total || limit, limit)) publish()
        else if (!flush.running) flush.start()
    }

    function formatMemory(raw) {
        // top can still scale a large RES even with -e k.
        const kib = Number(raw)
        if (!isFinite(kib)) return raw.toUpperCase()
        if (kib >= 1048576) return (kib / 1048576).toFixed(1) + "G"
        if (kib >= 1024) return Math.round(kib / 1024) + "M"
        return kib + "K"
    }
}
