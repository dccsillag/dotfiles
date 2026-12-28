pragma Singleton
import QtQuick
import Quickshell

Singleton {
    // Keep these roles in sync with eww.scss, Rofi and XMonad.
    readonly property color background: "#181818"
    readonly property color hover: "#242424"
    readonly property color active: "#303030"
    readonly property color pressed: "#383838"
    readonly property color separator: "#454545"
    readonly property color text: "#dedede"
    readonly property color secondary: "#aaaaaa"
    readonly property color inactive: "#808080"
    readonly property color emphasis: "#ffffff"
    readonly property color accent: "#c8acf6"
    readonly property color accentText: "#121212"
    readonly property color critical: "#e6194b"
    readonly property color neutral: "#cccccc"
    readonly property color medium: "#e6b778"
    readonly property color heavy: "#f45143"
    readonly property color vpn: "#808000"

    readonly property string family: "Lato"
    // readonly property string family: "DejaVu Sans" // Matches Eww's rendered font.
    readonly property string icons: "Symbols Nerd Font"
    readonly property int body: 16
    readonly property int small: 14
    readonly property int caption: 11

    readonly property int marginX: 14
    readonly property int marginY: 7
    readonly property int padding: 2
    readonly property int groupPadding: 15
    readonly property int iconPadding: 9 // 5px padding + 4px margin
    readonly property int radius: 12
    readonly property int innerRadius: 8
}
