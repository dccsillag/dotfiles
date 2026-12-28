import QtQuick
import qs

// Keep the label in its Row until the exit finishes. A single animated value
// lets a new state reverse the reveal without resetting position or opacity.
Item {
    id: reveal
    property bool shown: false
    property real progress: shown ? 1 : 0

    visible: progress > 0
    opacity: progress
    // Reveal the child at its natural width without changing its alignment.
    width: Math.round(childrenRect.width * progress)
    clip: progress < 1
    transform: Translate { x: Math.round(Motion.slide * (reveal.progress - 1)) }

    Behavior on progress {
        NumberAnimation { duration: Motion.reveal; easing.type: Motion.revealCurve }
    }
}
