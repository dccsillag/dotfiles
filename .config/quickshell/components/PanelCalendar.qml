pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls
import qs

Column {
    id: calendar
    required property date today
    width: 7 * 60
    readonly property int rowHeight: 50
    readonly property int weekStart: weekdays.locale.firstDayOfWeek
    property date displayedMonth: new Date(today.getFullYear(), today.getMonth(), 1, 12)
    property int cursor: 0
    property int count: 0
    readonly property int first: firstCell(displayedMonth)
    readonly property int last: first + new Date(displayedMonth.getFullYear(),
                                                displayedMonth.getMonth() + 1, 0, 12).getDate() - 1
    readonly property date selectedDate: dateAt(cursor)

    // Like MonthGrid, show a full preceding week if the month starts on weekStart.
    function firstCell(month) {
        return (month.getDay() - weekStart + 7) % 7 || 7
    }

    // Construct local calendar dates at noon, not by adding 24-hour intervals.
    function dateAt(index) {
        return new Date(displayedMonth.getFullYear(), displayedMonth.getMonth(), 1 + index - first, 12)
    }

    function selectDate(date) {
        displayedMonth = new Date(date.getFullYear(), date.getMonth(), 1, 12)
        cursor = first + date.getDate() - 1
        count = 0
    }

    function shiftMonth(delta) {
        displayedMonth = new Date(displayedMonth.getFullYear(), displayedMonth.getMonth() + delta, 1, 12)
        count = 0 // Keep the same cell, even if it belongs to an adjacent month.
    }

    function moveWeeks(delta) {
        // Check each boundary in turn: overlapping months can share two rows.
        const step = delta < 0 ? -7 : 7
        for (let i = 0; i < Math.abs(delta); ++i) {
            const next = cursor + step
            if (next < 0 || next >= 42) selectDate(dateAt(next))
            else cursor = next
        }
    }

    function navigate(key) {
        if (/^[0-9]$/.test(key) && (key !== "0" || count)) {
            count = Math.min(999, count * 10 + Number(key))
            return true
        }
        const n = count || 1
        count = 0
        const left = cursor - cursor % 7
        switch (key) {
        case "h": cursor = Math.max(left, cursor - n); break
        case "l": cursor = Math.min(left + 6, cursor + n); break
        case "j": moveWeeks(n); break
        case "k": moveWeeks(-n); break
        case "J": shiftMonth(n); break
        case "K": shiftMonth(-n); break
        case "0": cursor = left; break
        case "$": cursor = left + 6; break
        case "H": cursor = first; break
        case "L": cursor = last; break
        case "t": selectDate(today); break
        default: return false
        }
        return true
    }

    Component.onCompleted: selectDate(today)
    Keys.onPressed: event => {
        // Pressing Shift between the count and J/K must not consume the count.
        if (!event.text || (event.modifiers & (Qt.ControlModifier | Qt.AltModifier | Qt.MetaModifier))) return
        event.accepted = navigate(event.text)
    }
    WheelHandler {
        onWheel: event => {
            if (event.angleDelta.y) calendar.shiftMonth(event.angleDelta.y > 0 ? -1 : 1)
        }
    }

    component MonthChevron: PanelText {
        id: arrow
        required property int direction
        width: calendar.width / 7
        height: 44
        horizontalAlignment: Text.AlignHCenter
        text: direction < 0 ? "‹" : "›"
        font.pixelSize: 26
        color: tap.pressed ? Theme.accent : hover.hovered ? Theme.emphasis : Theme.secondary
        HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
        TapHandler { id: tap; onTapped: calendar.shiftMonth(arrow.direction) }
    }

    Row {
        topPadding: 12
        MonthChevron { direction: -1 }
        PanelText {
            width: calendar.width * 5 / 7
            height: 44
            horizontalAlignment: Text.AlignHCenter
            text: calendar.displayedMonth.toLocaleDateString(weekdays.locale, "MMMM yyyy")
            font.bold: true
            HoverHandler { cursorShape: Qt.PointingHandCursor }
            TapHandler { onTapped: calendar.selectDate(calendar.today) }
        }
        MonthChevron { direction: 1 }
    }
    DayOfWeekRow {
        id: weekdays
        width: calendar.width
        height: calendar.rowHeight
        spacing: 0
        delegate: PanelText {
            required property var model
            text: model.shortName
            font.pixelSize: Theme.small
            horizontalAlignment: Text.AlignHCenter
            color: Theme.secondary
        }
    }
    Grid {
        columns: 7
        Repeater {
            model: 42
            delegate: Item {
                id: cell
                required property int index
                readonly property date day: calendar.dateAt(index)
                readonly property bool selected: calendar.cursor === index
                readonly property bool current: day.toDateString() === calendar.today.toDateString()
                width: calendar.width / 7
                height: calendar.rowHeight

                Rectangle {
                    anchors.centerIn: parent
                    width: 36
                    height: width
                    radius: width / 2
                    visible: cell.selected || hover.hovered
                    color: cell.selected ? Theme.accent : Theme.separator
                }
                PanelText {
                    anchors.fill: parent
                    text: cell.day.getDate()
                    horizontalAlignment: Text.AlignHCenter
                    font.bold: cell.current
                    color: cell.selected ? Theme.accentText : cell.current ? Theme.accent
                           : cell.day.getMonth() === calendar.displayedMonth.getMonth() ? Theme.text : Theme.inactive
                }
                HoverHandler { id: hover; cursorShape: Qt.PointingHandCursor }
                TapHandler {
                    onTapped: {
                        calendar.count = 0
                        calendar.cursor = cell.index
                    }
                }
            }
        }
    }
}
