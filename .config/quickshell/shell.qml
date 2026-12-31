//@ pragma Env RESOURCE_NAME = quickshell-bar

import QtQuick
import Quickshell
import qs.services
import qs.bar
import qs.components

ShellRoot {
    Component.onCompleted: NightLight.refresh()
    Bar { screen: Quickshell.screens[0] }
    Osd { screen: Quickshell.screens[0] }
}
