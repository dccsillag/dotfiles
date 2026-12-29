import QtQuick
import Quickshell.Services.Pipewire

// Bound only for the lifetime of the control panel. Device names and types are
// available unbound; stream metadata and all volume controls need tracking.
PwObjectTracker {
    id: state
    readonly property bool online: Pipewire.ready
    readonly property PwNode output: Pipewire.defaultAudioSink
    readonly property PwNode input: Pipewire.defaultAudioSource
    readonly property var devices: Pipewire.nodes.values.filter(n => n?.audio && !n.isStream)
    readonly property var outputs: devices.filter(n => n.isSink)
    readonly property var inputs: devices.filter(n => (n.type & PwNodeType.Source) !== 0)
    // In Quickshell AudioOutStream carries the Sink flag, capture carries Source.
    readonly property var streams: Pipewire.nodes.values.filter(n => n?.audio && n.isStream && n.isSink)
    objects: [output, input].concat(streams)

    readonly property string summary: {
        if (!online) return "PipeWire unavailable"
        if (!output) return "No output"
        const audio = controls(output)
        if (!audio) return "Connecting…"
        const level = audio.muted ? "Muted" : Math.round(audio.volume * 100) + "%"
        return level + " · " + (output.nickname || label(output))
    }

    function controls(node) {
        return node?.ready ? node.audio : null
    }

    function label(node) {
        if (!node) return "No device"
        const app = node.isStream && node.ready && node.properties["application.name"]
        return app || node.description || node.nickname || node.name
    }

    // Follow actual stream links, not the preferred or default device. Link
    // groups already combine the channels for each source/destination pair.
    function outputLabel(stream) {
        if (!stream?.isStream) return ""
        return Pipewire.linkGroups.values
            .filter(link => link?.source === stream && outputs.includes(link.target))
            .map(link => label(link.target))
            .join(" · ")
    }

    function choose(node, isInput) {
        if (!node || !(isInput ? inputs : outputs).includes(node)) return
        if (isInput) Pipewire.preferredDefaultAudioSource = node
        else Pipewire.preferredDefaultAudioSink = node
    }

    function setLevel(node, percent) {
        const audio = controls(node)
        if (audio) audio.volume = Math.max(0, Math.min(100, percent)) / 100
    }

    function toggle(node) {
        const audio = controls(node)
        if (audio) audio.muted = !audio.muted
    }
}
