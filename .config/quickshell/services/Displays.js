// Use RandR output order, not Qt's logical screens or Xinerama coordinates.
function connected(output) {
    const displays = []
    for (const block of output.split(/\n(?=\S)/)) {
        const connector = /^(\S+) connected\b/.exec(block)
        if (!connector) continue
        const edid = /\n\s*EDID:\s*((?:[0-9a-fA-F]{32}\s*)+)/.exec(block)
        let name = ""
        if (edid) {
            const hex = edid[1].replace(/\s/g, "").toLowerCase()
            // The base EDID has four 18-byte descriptors starting at byte 54.
            for (let i = 54; i <= 108; i += 18) {
                const descriptor = hex.slice(i * 2, (i + 18) * 2)
                if (!descriptor.startsWith("000000fc00")) continue
                for (let j = 10; j < descriptor.length; j += 2) {
                    const code = parseInt(descriptor.slice(j, j + 2), 16)
                    if (code < 32 || code > 126) break
                    name += String.fromCharCode(code)
                }
                name = name.trim()
                break
            }
        }
        displays.push({ connector: connector[1], name: name })
    }
    return displays
}
