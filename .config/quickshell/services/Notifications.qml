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

    PersistentProperties {
        id: settings
        reloadableId: "notifications"
        property bool dnd: false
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
            if (notice.transient && (service.dnd || service.reading || notice.lastGeneration)) return
            notice.tracked = true
            const entry = factory.createObject(service, { notice })
            entry.present(notice.lastGeneration)
        }
    }

    // The service owns the lifetime, not the popup or history delegates. A
    // default timeout hides the popup but leaves actions usable in history.
    Component {
        id: factory
        Scope {
            id: entry
            required property Notification notice
            property string received
            property bool popup: false
            property bool unread: false
            property bool hovered: false
            property bool live: true
            readonly property bool critical: notice.urgency === NotificationUrgency.Critical
            readonly property var defaultAction: live
                ? Array.from(notice.actions).find(action => action.identifier === "default") ?? null : null

            function present(restored) {
                if (!live) return
                // The server doesn't supply the original time on reload.
                received = restored ? "" : Qt.formatTime(new Date(), "HH:mm")
                unread = !restored && !service.reading
                // Replacements resize in place in whichever view is open. A
                // fresh arrival can still reclaim a slot that's fading out.
                const wasPopup = popup
                popup = unread && !service.dnd
                if (!service.reading || !service.entries.includes(entry))
                    service.entries = [entry, ...service.entries.filter(other => other !== entry)]
                if (popup && !wasPopup)
                    service.toasts = [entry, ...service.toasts.filter(other => other !== entry)]
                // Don't replay a backlog after a burst or after leaving DND.
                for (const excess of service.popups.slice(3)) excess.hide()
                for (const excess of service.entries.slice(60)) excess.dismiss()
                if (!popup && notice.transient) hide()
                else resetTimeout()
            }

            function hide() {
                popup = false
                if (notice.transient && live) notice.expire()
                else if (notice.expireTimeout < 0) timeout.stop()
            }

            function dismiss() {
                if (live) notice.dismiss()
                else service.remove(entry)
            }

            // Quickshell passes through the freedesktop timeout in milliseconds.
            // Zero means never expire; -1 leaves the policy to the server.
            Timer {
                id: timeout
                interval: entry.notice.expireTimeout > 0 ? entry.notice.expireTimeout
                    : entry.notice.urgency === NotificationUrgency.Low ? 3500 : 6000
                onTriggered: {
                    if (entry.notice.expireTimeout > 0) entry.notice.expire()
                    else entry.hide()
                }
            }
            function resetTimeout() {
                timeout.stop()
                if (!live || hovered) return
                if (notice.expireTimeout > 0 || (popup && notice.expireTimeout < 0 && !critical))
                    timeout.start()
            }
            onHoveredChanged: resetTimeout()

            // Keep only the content of expired notifications, not their actions.
            RetainableLock { object: entry.notice; locked: true }
            Connections {
                target: entry.notice
                function onClosed(reason) {
                    timeout.stop()
                    entry.live = false
                    entry.popup = false
                    if (entry.notice.transient || reason !== NotificationCloseReason.Expired)
                        service.remove(entry)
                }
                // Replaces-id mutates the original object. Coalesce the property
                // changes from one update before restarting the timer.
                function onSummaryChanged() { Qt.callLater(entry.refresh) }
                function onBodyChanged() { Qt.callLater(entry.refresh) }
                function onAppNameChanged() { Qt.callLater(entry.refresh) }
                function onTransientChanged() { Qt.callLater(entry.refresh) }
                function onUrgencyChanged() { Qt.callLater(entry.refresh) }
                function onExpireTimeoutChanged() { Qt.callLater(entry.refresh) }
                function onActionsChanged() { Qt.callLater(entry.refresh) }
            }
            function refresh() { present(false) }
        }
    }
}
