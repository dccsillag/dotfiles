import QtQuick
import qs

PanelText {
    id: spinner
    width: 22; height: 22
    horizontalAlignment: Text.AlignHCenter
    font.family: Theme.icons
    font.pixelSize: 18
    text: ""
    color: Theme.accent
    RotationAnimator on rotation {
        from: 0; to: 360
        duration: 900
        loops: Animation.Infinite
        running: spinner.visible
    }
}
