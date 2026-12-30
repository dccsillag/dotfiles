pragma Singleton
pragma ComponentBehavior: Bound
import QtQuick
import Quickshell
import Quickshell.Services.Notifications

Singleton {
    id: service
    property alias dnd: settings.dnd
    property bool reading: false
    property var entries: []
    readonly property var history: entries.filter(entry => !entry.notice.transient)
    readonly property int unread: history.filter(entry => entry.unread).length
    // A dismissed card can still be fading out, but must no longer receive IPC actions.
    property var toasts: []
    readonly property var popups: toasts.filter(entry => entry.popup)

    // The server re-emits tracked notifications without timestamps on reload.
    // Only pass plain data between the old and new QML engines.
    property var previous: ({})
    PersistentProperties {
        id: settings
        reloadableId: "notifications"
        property bool dnd: false
        property string snapshot: "{}"
        onLoaded: {
            service.previous = JSON.parse(snapshot)
            snapshot = Qt.binding(() => {
                const saved = {}
                for (const item of service.entries)
                    saved[item.notice.id] = { receivedAt: item.receivedAt, popup: item.popup, unread: item.unread }
                return JSON.stringify(saved)
            })
        }
    }

    // One clock for visible ages only. It never controls notification lifetimes.
    SystemClock {
        id: clock
        enabled: service.toasts.length > 0
        precision: SystemClock.Seconds
    }

    function ageLabel(elapsedMs) {
        const minutes = Math.floor(elapsedMs / 60000)
        if (minutes < 1) return ""
        if (minutes < 60) return minutes + "m ago"
        if (minutes < 1440) return Math.floor(minutes / 60) + "h ago"
        return Math.floor(minutes / 1440) + "d ago"
    }

    onDndChanged: if (dnd) hidePopups()
    onReadingChanged: if (reading) {
        hidePopups()
        for (const entry of history) entry.unread = false
    }

    function hidePopups() {
        for (const entry of popups) entry.hide()
    }

    function clear() {
        for (const entry of history) entry.dismiss()
    }

    function remove(entry) {
        entries = entries.filter(other => other !== entry)
        if (!toasts.includes(entry)) entry.destroy()
    }

    function finishExit(entry) {
        if (entry.popup) return // A replacement arrived during the exit.
        toasts = toasts.filter(other => other !== entry)
        if (!entries.includes(entry)) entry.destroy()
    }

    NotificationServer {
        actionsSupported: true
        bodyMarkupSupported: true
        persistenceSupported: true
        onNotification: notice => {
            const saved = notice.lastGeneration ? service.previous[notice.id] ?? {} : null
            if (notice.transient && (service.dnd || service.reading || (saved && !saved.popup))) return
            notice.tracked = true
            const entry = factory.createObject(service, { notice })
            entry.present(saved)
        }
    }

    // Ignore client timeouts. Hiding a popup leaves its actions usable in
    // history unless the sender explicitly requested a transient notification.
    Component {
        id: factory
        Scope {
            id: entry
            required property Notification notice
            property double receivedAt: 0
            readonly property string received: receivedAt ? Qt.formatTime(new Date(receivedAt), "HH:mm") : ""
            // Keep the label in place through the dismissal animation.
            readonly property string age: receivedAt && service.toasts.includes(entry)
                ? service.ageLabel(clock.date.getTime() - receivedAt) : ""
            property bool popup: false
            property bool unread: false
            property bool live: true
            readonly property bool critical: notice.urgency === NotificationUrgency.Critical
            readonly property var defaultAction: live
                ? Array.from(notice.actions).find(action => action.identifier === "default") ?? null : null

            function present(saved) {
                if (!live) return
                receivedAt = saved ? saved.receivedAt ?? 0 : Date.now()
                unread = !service.reading && (!saved || !!saved.unread)
                // Replacements resize in place in whichever view is open. A
                // fresh arrival can still reclaim a slot that's fading out.
                const wasPopup = popup
                popup = unread && !service.dnd && (!saved || !!saved.popup)
                if (!service.reading || !service.entries.includes(entry))
                    service.entries = [entry, ...service.entries.filter(other => other !== entry)]
                if (popup && !wasPopup)
                    service.toasts = [entry, ...service.toasts.filter(other => other !== entry)]
                // Don't replay a backlog after a burst or after leaving DND.
                for (const excess of service.popups.slice(3)) excess.hide()
                for (const excess of service.entries.slice(60)) excess.dismiss()
                if (!popup && notice.transient) hide()
            }

            function hide() {
                popup = false
                if (notice.transient) dismiss()
            }

            function dismiss() {
                if (live) notice.dismiss()
            }

            // Keep the card's content alive through its exit animation.
            RetainableLock { object: entry.notice; locked: true }
            Connections {
                target: entry.notice
                function onClosed() {
                    entry.live = false
                    entry.popup = false
                    service.remove(entry)
                }
                // Coalesce a replacement's property changes into one new receipt.
                function onSummaryChanged() { Qt.callLater(entry.refresh) }
                function onBodyChanged() { Qt.callLater(entry.refresh) }
                function onAppNameChanged() { Qt.callLater(entry.refresh) }
                function onTransientChanged() { Qt.callLater(entry.refresh) }
                function onUrgencyChanged() { Qt.callLater(entry.refresh) }
                function onActionsChanged() { Qt.callLater(entry.refresh) }
            }
            function refresh() { present(null) }
        }
    }
}
