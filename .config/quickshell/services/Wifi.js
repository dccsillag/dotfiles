// Leave enterprise, WEP and unknown security types to a full network editor.
function joinMode(security) {
    if (!security || security === "--") return "open"
    return /^WPA[123]?(?: WPA[123]?)*$/.test(security) ? "personal" : "unsupported"
}

function status(text) {
    const lines = text.split("\n")
    const header = lines.shift()
    const match = /^(on|off):(.+)$/.exec(header)
    if (!match) return { error: header || "NetworkManager unavailable", networks: [] }

    // Collapse access points by SSID, preserving the actual associated AP even
    // when a neighbouring access point has a stronger signal.
    const byName = new Map()
    for (const line of lines) {
        const row = /^([^:]*):(\d+):([^:]*):((?:[\da-f]{2}:){5}[\da-f]{2}):(.+)$/i.exec(line)
        if (!row) continue
        const network = { active: row[1] === "*", signal: Number(row[2]), security: row[3],
                          mode: joinMode(row[3]), bssid: row[4], ssid: row[5] }
        const old = byName.get(network.ssid)
        if (!old || network.active || (!old.active && network.signal > old.signal))
            byName.set(network.ssid, network)
    }
    const networks = Array.from(byName.values()).sort((a, b) => Number(b.active) - Number(a.active)
        || b.signal - a.signal || a.ssid.localeCompare(b.ssid))
    return { iface: match[2], powered: match[1] === "on", networks: networks,
             error: lines.includes("list-error") ? "Could not read networks" : "" }
}

function saved(text) {
    const profiles = new Map()
    for (const line of text.split("\n")) {
        const row = /^([0-9a-fA-F-]{36}):(.+)$/.exec(line)
        if (row && !profiles.has(row[2])) profiles.set(row[2], row[1])
    }
    return profiles
}
