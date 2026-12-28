import QtQuick
import Quickshell.Io

// One invocation at a time, including when a command outlasts its interval.
Timer {
    id: poll
    required property list<string> command
    signal sample(string output)

    running: true
    triggeredOnStart: true
    repeat: true
    onTriggered: if (!process.running) process.running = true

    property Process process: Process {
        command: poll.command
        stdout: StdioCollector {
            onStreamFinished: poll.sample(text.trim())
        }
    }
}
