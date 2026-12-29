import QtQuick
import Quickshell
import Quickshell.Io
import Quickshell.Services.Pipewire
import "Audio.js" as AudioGraph

// Bound only for the lifetime of the control panel. Device names and types are
// available unbound; stream metadata and all volume controls need tracking.
Item {
    id: sound
    property var server: ({ backend: "native", routes: [] })
    readonly property bool online: Pipewire.ready
    readonly property PwNode output: AudioGraph.defaultNode(server, outputs, false, Pipewire.defaultAudioSink)
    readonly property PwNode input: AudioGraph.defaultNode(server, inputs, true, Pipewire.defaultAudioSource)
    readonly property var devices: Pipewire.nodes.values.filter(n => n?.audio && !n.isStream)
    readonly property var outputs: devices.filter(n => n.isSink)
    readonly property var inputs: devices.filter(n => !n.isSink || (n.type & PwNodeType.Source) !== 0)
    // In Quickshell AudioOutStream carries the Sink flag, capture carries Source.
    readonly property var streams: Pipewire.nodes.values.filter(n => n?.audio && n.isStream && n.isSink)
    // Non-default outputs also need binding to resolve target.object serials.
    PwObjectTracker { objects: [sound.input].concat(sound.outputs, sound.streams) }

    // A stream can appear between the initial pactl snapshot and subscribe.
    onStreamsChanged: if (server.backend === "pulse") refresh.restart()

    // Read on open, then coalesce external changes and stream moves. Ignore
    // client events: pactl itself creates a new client for each query.
    Process {
        id: readServer
        command: ["bash", Quickshell.shellPath("services/audio.sh")]
        running: true
        stdout: StdioCollector {
            onStreamFinished: sound.server = AudioGraph.snapshot(text)
        }
    }
    Process {
        id: events
        command: ["env", "LC_ALL=C", "pactl", "subscribe"]
        running: sound.server.backend === "pulse"
        onStarted: refresh.restart()
        stdout: SplitParser {
            onRead: line => {
                if (/ on (server|sink|source|sink-input) #/.test(line) && !refresh.running) refresh.start()
            }
        }
    }
    Connections {
        target: Pipewire
        function onDefaultAudioSinkChanged() { refresh.restart() }
        function onDefaultAudioSourceChanged() { refresh.restart() }
    }
    Timer {
        id: refresh
        interval: 100
        onTriggered: {
            if (readServer.running) restart()
            else readServer.running = true
        }
    }
    Timer {
        interval: 2000; repeat: true
        running: !events.running && sound.server.backend !== "native"
        onTriggered: refresh.restart()
    }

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

    function outputLabel(stream) {
        if (!stream?.isStream) return ""
        const targets = AudioGraph.destinations(stream, Pipewire.links.values, outputs)
        if (targets.length) return targets.map(n => label(n) || "Output #" + n.id).join(" · ")
        const route = AudioGraph.pulseRoute(stream, server.routes)
        if (route) {
            const sink = outputs.find(n => n.name === route.name)
            return sink ? label(sink) || route.name : route.name
        }
        const target = AudioGraph.requestedOutput(stream, outputs)
        if (target) return "Target: " + (label(target) || "Output #" + target.id)
        return stream.ready ? "Route unavailable" : "Connecting…"
    }

    property string changeMessage: ""
    property PwNode requested: null
    property bool changingInput: false
    function choose(node, isInput) {
        if (!node || change.running || !(isInput ? inputs : outputs).some(n => n.id === node.id)) return
        requested = node
        changingInput = isInput
        verify.stop()
        dismiss.stop()
        changeMessage = isInput ? "Switching input…" : "Switching output…"
        if (server.backend === "pulse" && node.name) {
            change.command = ["pactl", isInput ? "set-default-source" : "set-default-sink", node.name]
            change.running = true
        } else if (server.backend === "wireplumber") {
            change.command = ["wpctl", "set-default", String(node.id)]
            change.running = true
        } else {
            if (isInput) Pipewire.preferredDefaultAudioSource = node
            else Pipewire.preferredDefaultAudioSink = node
            verify.restart()
        }
    }
    function finishChange(success) {
        changeMessage = success ? "" : changingInput ? "Could not change default input" : "Could not change default output"
        requested = null
        if (!success) dismiss.restart()
    }
    Process {
        id: change
        onExited: code => {
            refresh.restart()
            if (code) sound.finishChange(false)
            else verify.restart()
        }
    }
    Timer {
        id: verify
        interval: 1200
        onTriggered: {
            const effective = sound.changingInput ? sound.input : sound.output
            sound.finishChange(!!sound.requested && sound.requested.id === effective?.id)
        }
    }
    Timer { id: dismiss; interval: 3500; onTriggered: sound.changeMessage = "" }

    function setLevel(node, percent) {
        const audio = controls(node)
        if (audio) audio.volume = Math.max(0, Math.min(100, percent)) / 100
    }

    function toggle(node) {
        const audio = controls(node)
        if (audio) audio.muted = !audio.muted
    }
}
