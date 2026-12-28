import QtQuick
import QtQuick.Controls
import qs
import qs.components

Column {
    id: calendar
    width: 448 - 2 * Theme.panelPadding
    readonly property int rowHeight: 44
    PanelText {
        width: calendar.width
        height: 56
        topPadding: 12
        horizontalAlignment: Text.AlignHCenter
        text: month.title
        font.bold: true
    }
    DayOfWeekRow {
        width: calendar.width
        height: calendar.rowHeight
        spacing: 0
        locale: month.locale
        delegate: PanelText {
            required property var model
            text: model.shortName
            font.pixelSize: Theme.small
            horizontalAlignment: Text.AlignHCenter
            color: Theme.secondary
        }
    }
    MonthGrid {
        id: month
        width: calendar.width
        height: 6 * calendar.rowHeight
        spacing: 0
        delegate: PanelText {
            required property var model
            text: model.day
            horizontalAlignment: Text.AlignHCenter
            font.bold: model.today
            color: model.today ? Theme.accent : model.month === month.month ? Theme.text : Theme.inactive
        }
    }
}
