function snapshot(text) {
    const lines = text.split("\n")
    const backend = lines[0]
    const result = { backend, sink: lines[1], source: lines[2], routes: [] }
    const split = lines.indexOf("---", 3)
    if (backend !== "pulse" || split < 0) return result
    const sinks = new Map()
    for (const line of lines.slice(3, split)) {
        const fields = line.split("\t")
        if (fields.length >= 2) sinks.set(fields[0], fields[1])
    }
    // Older pactl builds may support the default queries but not JSON.
    let inputs
    try { inputs = JSON.parse(lines.slice(split + 1).join("\n")) }
    catch (_) { return result }
    if (!Array.isArray(inputs)) return result
    for (const input of inputs) {
        const name = sinks.get(String(input.sink))
        if (!name) continue
        const props = input.properties ?? {}
        result.routes.push({ name, serial: props["object.serial"], id: props["object.id"], index: input.index })
    }
    return result
}

function defaultNode(server, devices, isInput, fallback) {
    const key = isInput ? server.source : server.sink
    if (!key) return fallback
    return devices.find(n => server.backend === "pulse" ? n.name === key : String(n.id) === key) ?? fallback
}

// Follow outgoing links by stable graph IDs. A stereo pair is two links, and
// an intermediate filter can have several outputs or even a feedback loop.
function destinations(stream, links, outputs) {
    const visited = new Set([stream.id])
    const queue = [stream.id]
    const found = []
    for (let i = 0; i < queue.length; ++i) {
        for (const link of links) {
            if (link?.source?.id !== queue[i]) continue
            const id = link.target?.id
            if (id === undefined || visited.has(id)) continue
            visited.add(id)
            const output = outputs.find(n => n.id === id)
            if (output) found.push(output)
            else queue.push(id)
        }
    }
    return found
}

// A paused or still-linking stream can have a requested device but no links.
// target.object uses an object serial; the older node.target uses a node ID.
function requestedOutput(stream, outputs) {
    if (!stream.ready) return null
    const props = stream.properties
    const target = props["target.object"] ?? props["node.target"]
    if (target == null || target === "") return null
    const key = String(target)
    return outputs.find(n => n.name === key) ?? outputs.find(n => {
        if (props["target.object"] == null) return String(n.id) === key
        const serial = n.ready ? n.properties["object.serial"] : null
        return serial != null && String(serial) === key
    }) ?? null
}

function pulseRoute(stream, routes) {
    const serial = stream.ready ? stream.properties["object.serial"] : null
    // Pulse indexes and PipeWire node IDs are different namespaces. Prefer
    // object.serial, then object.id; pipewire-pulse also uses serial as index.
    return (serial != null && routes.find(r => r.serial != null && String(r.serial) === String(serial)))
        || routes.find(r => r.id != null && Number(r.id) === stream.id && (serial == null || r.serial == null))
        || (serial != null && routes.find(r => r.serial == null && String(r.index) === String(serial)))
}
