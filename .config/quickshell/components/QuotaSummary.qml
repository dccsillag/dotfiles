pragma ComponentBehavior: Bound
import QtQuick
import Quickshell

Column {
    id: summary
    required property var quota
    spacing: 2

    SystemClock { id: clock; precision: SystemClock.Minutes }

    // Older codex-usage output only provides a single, relative reset_in.
    function resetTime(period) {
        const raw = period?.reset_at ?? period?.resets_at
        if (!raw) return 0
        const n = Number(raw)
        return isFinite(n) ? (n < 1e12 ? n * 1000 : n) : Date.parse(raw) || 0
    }

    function remaining(ms) {
        const minutes = Math.ceil(ms / 60000)
        const hours = Math.floor(minutes / 60)
        if (hours >= 24) return Math.floor(hours / 24) + "d " + hours % 24 + "h"
        return (hours ? hours + "h " : "") + minutes % 60 + "m"
    }

    DetailReading {
        heading: true
        label: "AI usage (Codex)"
        value: summary.quota?.reset_in && !shortLimit.countdown && !longLimit.countdown
               ? "Next reset in ~" + summary.quota.reset_in : ""
    }

    component Limit: DetailReading {
        required property var period
        readonly property real reset: summary.resetTime(period)
        readonly property real remainingMs: reset - clock.date.getTime()
        readonly property string countdown: remainingMs > 0 ? summary.remaining(remainingMs)
                                                             : (period?.reset_in ?? "")
        valueFirst: true
        valueFormat: Text.StyledText
        value: period?.remaining_percent == null ? "—"
               : "<b>" + Number(period.remaining_percent) + "%</b> left" + (countdown ? "," : "")
        note: countdown ? "resets in ~" + countdown : ""
    }

    Limit { id: shortLimit; label: "(5h limit)"; period: summary.quota?.five_hour }
    Limit { id: longLimit; label: "(7d limit)"; period: summary.quota?.seven_day }
}
