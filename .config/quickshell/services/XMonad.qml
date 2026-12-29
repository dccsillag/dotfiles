pragma Singleton
import Quickshell
import Quickshell.Io

Singleton {
    id: xmonad
    readonly property string runtimeDir: Quickshell.env("XDG_RUNTIME_DIR") ?? ""
    readonly property var pages: parseManifest(manifest.loaded ? manifest.text() : "")

    FileView {
        id: manifest
        path: xmonad.runtimeDir ? xmonad.runtimeDir + "/xmonad-menu.tsv" : ""
        watchChanges: true
        onFileChanged: reload()
    }

    function ensureLoaded() {
        // The shell can start before XMonad has created the manifest.
        if (runtimeDir && !manifest.loaded) manifest.reload()
    }

    function parseManifest(text) {
        const result = { Programs: [], Scratchpads: [], System: [] }
        for (const line of text.split(/\r?\n/)) {
            if (!line.trim()) continue
            const fields = line.split("\t")
            // Older manifests omitted the icon, then the group ID.
            if (fields.length === 3) fields.splice(2, 0, "")
            if (fields.length === 4) fields.splice(1, 0, "0")
            const [page, group, binding, icon, label] = fields
            if (fields.length !== 5 || !Array.isArray(result[page]) || !/^-?\d+$/.test(group)
                    || !Number.isSafeInteger(Number(group)) || !label.trim() || !translate(binding)) {
                console.warn("Skipping invalid XMonad menu entry:", line)
                continue
            }
            const entries = result[page]
            entries.push({ group: Number(group), order: entries.length, binding, icon: icon.trim(), label })
        }
        // Break ties by TSV order rather than relying on the runtime's sort stability.
        for (const page in result)
            result[page].sort((a, b) => a.group - b.group || a.order - b.order)
        return result
    }

    // Only translate complete Super-prefixed sequences. Never send a partial
    // submap or pass unrecognised text through as an xdotool argument.
    function translate(binding) {
        const keys = []
        const names = { "<Return>": "Return", "<Space>": "space", "/": "slash", ";": "semicolon" }
        for (const chord of binding.trim().split(/\s+/)) {
            const match = /^M-((?:S-|C-)*)([a-z0-9/;]|<Return>|<Space>)$/.exec(chord)
            if (!match) return null
            // On this Xmodmap, xdotool's 'super' alias resolves to the wrong key.
            const parts = ["Super_R"]
            if (match[1].includes("C-")) parts.push("Control_L")
            if (match[1].includes("S-")) parts.push("Shift_L")
            parts.push(names[match[2]] ?? match[2])
            keys.push(parts.join("+"))
        }
        return keys
    }

    function execute(binding) {
        const keys = translate(binding)
        if (keys) Quickshell.execDetached(["xdotool", "key", "--clearmodifiers", "--delay", "12", ...keys])
    }
}
