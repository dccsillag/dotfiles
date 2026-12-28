import QtQuick
import qs
import qs.services

Row {
    id: usage
    property var quota: null
    readonly property var fiveHour: quota?.five_hour?.remaining_percent
    readonly property var sevenDay: quota?.seven_day?.remaining_percent
    readonly property string resetMessage: Math.min(fiveHour, sevenDay) < 35 && quota?.reset_in
        ? "(Next reset in ~" + quota.reset_in + ".)" : ""
    // Retain the outgoing text while its width and opacity animate to zero.
    onResetMessageChanged: if (resetMessage) reset.text = resetMessage

    leftPadding: Theme.iconPadding
    rightPadding: Theme.iconPadding
    spacing: 4

    component Percent: BarText {
        height: usage.height
        font.pixelSize: Theme.small
    }
    component Period: BarText {
        height: usage.height
        y: -3
        leftPadding: -1
        rightPadding: 5
        font.pixelSize: Theme.caption
        color: Theme.secondary
    }

    Percent {
        font.family: Theme.icons
        text: ""
        rightPadding: 4
    }
    Percent { text: (usage.fiveHour ?? "—") + "%" }
    Period { text: "5h" }
    Percent { text: (usage.sevenDay ?? "—") + "%" }
    Period { text: "7d" }
    RevealText {
        id: reset
        height: usage.height
        font.pixelSize: Theme.small
        shown: usage.resetMessage.length > 0
        color: Theme.inactive
    }

    Poll {
        interval: 5 * 60 * 1000
        command: ["codex-usage"]
        onSample: output => {
            if (!output) return
            try {
                const next = JSON.parse(output)
                if (next?.five_hour?.remaining_percent != null && next?.seven_day?.remaining_percent != null)
                    usage.quota = next
            } catch (error) {
                console.warn("Invalid JSON from codex-usage; keeping the last sample")
            }
        }
    }
}
