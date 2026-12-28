import QtQuick
import qs

// Single-line text. Center the cap height, not the font's full line box.
Item {
    id: root
    property alias text: label.text
    property alias color: label.color
    property alias font: label.font
    property alias leftPadding: label.leftPadding
    property alias rightPadding: label.rightPadding

    // The flat top and bottom of H give a stable reference even when the
    // displayed string gains descenders, punctuation or fallback glyphs.
    property string alignmentSample: "H"
    readonly property rect ink: metrics.tightBoundingRect
    implicitWidth: label.implicitWidth
    implicitHeight: label.implicitHeight
    baselineOffset: Math.floor((height - ink.height) / 2 - ink.y)

    TextMetrics {
        id: metrics
        font: label.font
        renderType: label.renderType
        text: root.alignmentSample
    }

    Text {
        id: label
        width: parent.width
        y: root.baselineOffset - baselineOffset
        color: Theme.text
        font.family: Theme.family
        font.pixelSize: Theme.body
        renderType: Text.NativeRendering
        textFormat: Text.PlainText
        horizontalAlignment: Text.AlignHCenter
    }
}
