import QtQuick

// Handle wheel input above the delegates without taking clicks or drags.
// Use Flickable's own motion so movementEnded still checks the selection.
PanelWheel {
    required property Flickable viewport
    parent: viewport
    onScroll: (pixels, angle) => {
        const distance = pixels || angle * 0.6
        if (!distance || viewport.contentHeight <= viewport.height) return
        const speed = Math.sqrt(2 * viewport.flickDeceleration * Math.abs(distance))
        viewport.flick(0, Math.sign(distance) * speed)
    }
}
