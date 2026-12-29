import QtQuick
import qs
import qs.services

Rectangle {
    id: badge
    property real progress: 1
    property real startWidth: 0
    property var entries: []

    // Make room early when expanding and keep it until late when shrinking.
    readonly property real resizeProgress: implicitWidth > startWidth
        ? 1 - Math.pow(1 - progress, 3) : Math.pow(progress, 3)
    implicitWidth: current.implicitWidth + 2 * Theme.groupPadding
    width: progress === 1 ? implicitWidth : Math.round(startWidth + (implicitWidth - startWidth) * resizeProgress)
    clip: true
    color: Theme.accent
    radius: Theme.innerRadius
    topRightRadius: Theme.radius - Theme.padding
    bottomRightRadius: topRightRadius

    function showWorkspace(title) {
        // XMonad's dynamic workspaces can be renumbered without changing focus.
        if (!title || title === current.text) return
        if (current.text) {
            startWidth = width
            previous.text = current.text
            slide.restart()
        }
        current.text = title
    }

    NumberAnimation {
        id: slide
        target: badge
        property: "progress"
        from: 0
        to: 1
        duration: Motion.workspace
        easing.type: Motion.workspaceCurve
    }

    component Name: BarText {
        width: badge.width
        height: badge.height
        color: Theme.accentText
        // Never show a partial word when the names have very different widths.
        readonly property real room: Math.max(0, (width - implicitWidth) / (2 * Theme.groupPadding))
    }
    Name {
        id: previous
        opacity: Math.min(1 - badge.progress, room)
        y: -Math.round(Motion.workspaceTravel * badge.progress)
    }
    Name {
        id: current
        opacity: Math.min(badge.progress, room)
        y: Math.round(Motion.workspaceTravel * (1 - badge.progress))
    }

    Poll {
        interval: 200
        command: ["wmctrl", "-d"]
        property string lastOutput: ""
        onSample: output => {
            if (!output || output === lastOutput) return
            lastOutput = output
            const entries = []
            for (const line of output.split("\n")) {
                // WA is either "N/A" (XMonad) or an origin followed by dimensions.
                const match = line.match(/^\s*(\d+)\s+([*-])\s+.*?WA:\s+(?:N\/A|\S+\s+\d+x\d+)\s+(.+)$/)
                if (!match) continue
                const name = match[3].trim()
                const active = match[2] === "*"
                entries.push({desktop: Number(match[1]), name, active})
                if (active) badge.showWorkspace(name)
            }
            badge.entries = entries
        }
    }
}
