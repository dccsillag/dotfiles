import QtQuick
import "NotificationMarkup.js" as Markup

PanelText {
    required property string value
    readonly property var formatted: Markup.format(value)
    text: formatted.text
    textFormat: formatted.plain ? Text.PlainText : formatted.rich ? Text.RichText : Text.StyledText
    visible: !!text
    wrapMode: Text.Wrap
    // Qt ignores maximumLineCount for RichText. Bound advanced spans too.
    height: formatted.rich ? Math.min(implicitHeight, maximumLineCount * Math.ceil(font.pixelSize * 1.35))
                           : implicitHeight
    clip: formatted.rich
}
