//@ pragma Env RESOURCE_NAME = quickshell-bar

import Quickshell
import qs.bar
import qs.components

ShellRoot {
    Bar { screen: Quickshell.screens[0] }
    Osd { screen: Quickshell.screens[0] }
}
