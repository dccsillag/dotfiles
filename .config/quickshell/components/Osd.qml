pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import Quickshell.Io
import Quickshell.Services.Pipewire
import "../services/Audio.js" as AudioGraph
import qs
import qs.services

PanelWindow {
    id: osd
    implicitWidth: 200
    implicitHeight: 200
    color: "transparent"
    exclusionMode: ExclusionMode.Ignore
    focusable: false
    mask: Region {}
    // Keep the click-through X11 dock mapped; only the card fades in and out.
    visible: true

    IpcHandler {
        target: "osd"
        function volume(): void { osd.present("volume") }
        function brightness(): void { osd.present("brightness") }
        function playPause(): void { osd.present("playback") }
        function doNotDisturb(): void { osd.present("dnd") }
        function lowBattery(): void { osd.present("battery") }
    }

    property string kind: ""
    property bool ready: false
    property int request: 0
    readonly property bool warning: kind === "battery"
    readonly property bool sampled: kind === "brightness" || kind === "playback"

    function present(next) {
        ++request
        refresh.stop()
        if (kind !== next || !dismiss.running) ready = false
        kind = next
        dismiss.interval = warning ? 4500 : 1000
        dismiss.restart()
        if (kind === "volume") {
            // A restored default may differ from Pipewire.defaultAudioSink.
            if (outputQuery.running) outputQuery.pending = true
            else outputQuery.running = true
        } else if (sampled) {
            sample()
            // XMonad may have spawned the change and the OSD concurrently.
            refresh.restart()
        } else {
            ready = true
        }
    }

    Timer { id: dismiss }
    Timer {
        id: refresh
        interval: 120
        onTriggered: if (dismiss.running) osd.sample()
    }

    // Resolve the server's effective default on each volume request. Keep the
    // selected node live so level and mute changes don't need another query.
    property var server: ({})
    readonly property var outputs: Pipewire.nodes.values.filter(n => n?.audio && n.isSink && !n.isStream)
    readonly property PwNode sink: AudioGraph.defaultNode(server, outputs, false, Pipewire.defaultAudioSink)
    Process {
        id: outputQuery
        property bool pending: false
        command: ["bash", Quickshell.shellPath("services/audio.sh"), "--output-only"]
        stdout: StdioCollector {
            onStreamFinished: {
                if (osd.kind !== "volume" || !dismiss.running) return
                osd.server = AudioGraph.snapshot(text)
                osd.ready = true
            }
        }
        onExited: {
            if (!pending) return
            pending = false
            if (osd.kind === "volume" && dismiss.running) running = true
        }
    }

    PwObjectTracker { objects: osd.sink ? [osd.sink] : [] }
    readonly property var audio: sink?.audio
    property real sampledLevel: -1
    property string playback: ""
    property real mediaPosition: 0
    property real mediaLength: 0

    function formatTime(microseconds) {
        const seconds = Math.floor(microseconds / 1000000)
        const hours = Math.floor(seconds / 3600)
        const minutes = Math.floor(seconds / 60) % 60
        const prefix = hours > 0 ? hours + ":" + String(minutes).padStart(2, "0") : String(minutes)
        return prefix + ":" + String(seconds % 60).padStart(2, "0")
    }

    function sample() {
        // Coalesce key repeats while a previous command is still in flight.
        if (reader.running) {
            refresh.restart()
            return
        }
        reader.ticket = request
        reader.command = kind === "brightness"
            ? ["brightnessctl", "-c", "backlight", "-m", "info"]
            : ["playerctl", "metadata", "--format", "{{status}}|{{position}}|{{mpris:length}}"]
        reader.running = true
    }

    Process {
        id: reader
        property int ticket
        stdout: StdioCollector {
            onStreamFinished: {
                if (reader.ticket !== osd.request || !dismiss.running || !text.trim()) return
                if (osd.kind === "brightness") {
                    const percent = parseFloat(text.trim().split(",")[3])
                    if (!isFinite(percent)) return
                    osd.sampledLevel = percent / 100
                } else {
                    const fields = text.trim().split("|")
                    const position = parseFloat(fields[1])
                    const length = parseFloat(fields[2])
                    osd.playback = fields[0]
                    const valid = isFinite(length) && length > 0 && isFinite(position) && position >= 0
                    osd.mediaLength = valid ? length : 0
                    osd.mediaPosition = valid ? Math.min(position, length) : 0
                    osd.sampledLevel = valid ? osd.mediaPosition / length : -1
                }
                osd.ready = true
            }
        }
    }

    readonly property real level: kind === "volume" ? (audio?.volume ?? 0) : sampled ? sampledLevel : -1
    readonly property string symbol: {
        switch (kind) {
        case "volume":
            if (!audio || audio.muted) return "󰖁"
            if (level <= 0) return "󰝟"
            const percent = Math.round(level * 100)
            return percent <= 10 ? "󰕿" : percent <= 65 ? "󰖀" : "󰕾"
        case "brightness": return level <= 0.15 ? "󰃞" : level < 0.85 ? "󰃟" : "󰃠"
        case "playback": return playback === "Playing" ? "󰐊" : playback === "Paused" ? "󰏤" : "󰓛"
        case "dnd": return Notifications.dnd ? "󰂛" : "󰂚"
        case "battery": return "󰂃"
        default: return ""
        }
    }

    Rectangle {
        id: card
        anchors.fill: parent
        radius: Theme.panelRadius
        color: "#242424"
        opacity: osd.ready && dismiss.running ? 1 : 0
        Behavior on opacity {
            enabled: osd.ready && !osd.warning
            NumberAnimation { duration: dismiss.running ? Motion.osdOpen : Motion.osdClose }
        }

        // Composite the toast-style outline over the card, not the desktop.
        Rectangle {
            anchors.fill: parent
            radius: card.radius
            visible: !osd.warning
            color: "transparent"
            border.width: 1
            border.color: Qt.alpha(Theme.emphasis, 0.09)
        }

        Rectangle {
            anchors.fill: parent
            radius: parent.radius
            visible: osd.warning
            color: Theme.critical
            SequentialAnimation on color {
                running: osd.warning && dismiss.running
                loops: Animation.Infinite
                ColorAnimation { from: Theme.critical; to: "#242424"; duration: Motion.osdPulse / 2 }
                ColorAnimation { from: "#242424"; to: Theme.critical; duration: Motion.osdPulse / 2 }
            }
        }

        TextMetrics {
            id: ink
            text: icon.text
            font: icon.font
            renderType: icon.renderType
        }
        TextMetrics {
            id: fullVolume
            text: "󰕾"
            font: icon.font
            renderType: icon.renderType
        }
        Text {
            id: icon
            text: osd.symbol
            font.family: Theme.icons
            font.pixelSize: osd.warning ? 106 : 96
            renderType: Text.NativeRendering
            color: osd.warning ? Theme.emphasis : osd.kind === "dnd" && Notifications.dnd ? Theme.medium : Theme.text
            // Align the speaker's left edge to the centered full-volume glyph.
            // Subtract each glyph's own bearing, even when the waves disappear.
            readonly property real referenceWidth: osd.kind === "volume"
                ? fullVolume.tightBoundingRect.width : ink.tightBoundingRect.width
            x: Math.round((parent.width - referenceWidth) / 2 - ink.tightBoundingRect.x)
            y: Math.round((parent.height - ink.tightBoundingRect.height) / 2 - ink.tightBoundingRect.y
                          - baselineOffset - (track.visible || caption.visible ? 19 : 0))
        }

        Rectangle {
            id: track
            visible: osd.level >= 0
            readonly property bool timeline: osd.kind === "playback"
            anchors { left: parent.left; right: parent.right; bottom: parent.bottom; margins: 24; bottomMargin: 40 }
            height: 8
            radius: height / 2
            color: Theme.separator
            Rectangle {
                height: parent.height
                radius: parent.radius
                width: parent.width * Math.max(0, Math.min(1, osd.level))
                color: osd.kind === "volume" && osd.audio?.muted ? Qt.alpha(Theme.accent, 0.45) : Theme.accent
                Behavior on width {
                    enabled: osd.ready && dismiss.running && card.opacity > 0
                    NumberAnimation { duration: Motion.osdLevel; easing.type: Easing.OutCubic }
                }
            }
            Row {
                visible: track.timeline
                anchors { horizontalCenter: parent.horizontalCenter; top: parent.bottom; topMargin: 8 }
                spacing: 4
                Text {
                    font.family: Theme.family
                    font.pixelSize: Theme.small
                    color: Theme.text
                    text: osd.formatTime(osd.mediaPosition)
                }
                Text {
                    font.family: Theme.family
                    font.pixelSize: Theme.small
                    color: Theme.secondary
                    text: "/ " + osd.formatTime(osd.mediaLength)
                }
            }
        }

        Text {
            id: caption
            anchors { horizontalCenter: parent.horizontalCenter; bottom: parent.bottom; bottomMargin: 26 }
            visible: osd.warning || osd.kind === "dnd"
            font.family: Theme.family
            font.pixelSize: osd.warning ? 24 : Theme.body
            font.bold: osd.warning
            color: osd.warning ? Theme.emphasis : Theme.text
            text: osd.warning ? (SystemStats.capacity >= 0 ? SystemStats.capacity + "%" : "Low battery")
                              : Notifications.dnd ? "Do not disturb" : "Notifications on"
        }
    }
}
