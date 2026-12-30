pragma ComponentBehavior: Bound
import QtQuick
import qs

Rectangle {
    id: card
    required property var entry
    property bool toast: false
    property bool selected: false
    property int actionIndex: -1
    // A ListView can release its delegate a frame after the entry is removed.
    readonly property var notice: entry?.notice
    // Preserve the button row while a disabled toast fades out.
    readonly property var buttons: notice && (toast || entry.live)
        ? Array.from(notice.actions).filter(action => action.identifier !== "default") : []
    readonly property int inset: toast ? 20 : 16
    readonly property int verticalInset: toast ? 16 : 14
    onSelectedChanged: if (!selected) actionIndex = -1
    onButtonsChanged: actionIndex = -1

    implicitHeight: content.implicitHeight + 2 * verticalInset
    radius: toast ? Theme.panelRadius : Theme.radius
    color: surface.pressed ? "#383838" : selected ? "#323232" : hover.hovered ? "#2a2a2a" : "#242424"
    Behavior on color { ColorAnimation { duration: Motion.hover } }

    // Only critical notifications get a stationary tint in the corner.
    Canvas {
        anchors.fill: parent
        visible: !!card.entry?.critical
        onVisibleChanged: if (visible) requestPaint()
        onPaint: {
            const ctx = getContext("2d")
            ctx.reset()
            const tint = ctx.createRadialGradient(0, 0, 0, 0, 0, width * 0.58)
            tint.addColorStop(0, Qt.alpha(Theme.heavy, 0.22))
            tint.addColorStop(1, Qt.alpha(Theme.heavy, 0))
            ctx.fillStyle = tint
            ctx.roundedRect(0, 0, width, height, card.radius, card.radius)
            ctx.fill()
        }
    }

    // Composite the border over the card and its tint, not over the desktop.
    Rectangle {
        anchors.fill: parent
        radius: card.radius
        color: "transparent"
        border.width: 1
        border.color: Qt.alpha(Theme.emphasis, card.toast ? 0.09 : 0.07)
    }

    HoverHandler { id: hover }
    MouseArea {
        id: surface
        anchors.fill: parent
        acceptedButtons: Qt.LeftButton | Qt.RightButton
        cursorShape: card.entry?.defaultAction ? Qt.PointingHandCursor : Qt.ArrowCursor
        onClicked: mouse => {
            if (mouse.button === Qt.RightButton) card.entry?.dismiss()
            else card.entry?.defaultAction?.invoke()
        }
    }

    Column {
        id: content
        x: card.inset; y: card.verticalInset
        width: parent.width - 2 * card.inset
        height: Math.max(0, card.height - y)
        clip: height < implicitHeight
        spacing: title.visible ? 2 : 6

        Item {
            width: parent.width
            height: 16
            PanelText {
                width: Math.max(0, parent.width - Math.max(closeButton.width, stamp.implicitWidth) - 8)
                height: parent.height
                text: card.notice?.appName || card.notice?.desktopEntry || "Notification"
                color: card.selected || card.entry?.critical ? Theme.neutral : "#999999"
                font.pixelSize: Theme.small - 2
                font.weight: Font.DemiBold
                font.letterSpacing: 0.4
            }
            PanelText {
                id: stamp
                anchors.right: parent.right
                height: parent.height
                text: card.toast ? "" : card.entry?.received ?? ""
                font.pixelSize: Theme.small - 2
                color: Theme.secondary
                opacity: 1 - closeButton.opacity
            }
            NotificationButton {
                id: closeButton
                anchors.right: parent.right
                anchors.rightMargin: -6
                anchors.verticalCenter: parent.verticalCenter
                width: 28; height: 28
                quiet: true
                enabled: hover.hovered
                opacity: hover.hovered ? 1 : 0
                Behavior on opacity { NumberAnimation { duration: Motion.hover } }
                text: "×"
                onClicked: card.entry?.dismiss()
            }
        }
        Column {
            width: parent.width
            spacing: 4
            Row {
                width: parent.width
                // Reserve the age's full width before wrapping or eliding the title.
                NotificationText {
                    id: title
                    width: Math.min(implicitWidth, Math.max(0, parent.width - age.implicitWidth))
                    value: card.notice?.summary ?? ""
                    color: Theme.text
                    font.pixelSize: Theme.body + 1
                    font.bold: true
                    maximumLineCount: card.toast ? 2 : 20
                }
                PanelText {
                    id: age
                    readonly property string label: card.toast ? card.entry?.age ?? "" : ""
                    text: label ? (title.visible ? "  " : "") + "(" + label + ")" : ""
                    visible: !!text
                    anchors.baseline: title.visible ? title.baseline : undefined
                    font.pixelSize: Theme.small - 1
                    color: "#999999"
                    opacity: visible ? 1 : 0
                    Behavior on opacity { NumberAnimation { duration: Motion.panelContentFade } }
                }
            }
            NotificationText {
                width: parent.width
                value: card.notice?.body ?? ""
                color: "#bbbbbb"
                font.pixelSize: Theme.body
                lineHeight: 1.18
                maximumLineCount: card.toast ? 4 : 100
            }
        }
        Flow {
            id: actions
            width: parent.width
            topPadding: 14 - content.spacing
            spacing: 8
            visible: card.buttons.length > 0

            // Fit up to three actions using the widest label plus its padding.
            // Balance rows so four short actions form two pairs, not 3 + 1.
            readonly property int columns: {
                const count = card.buttons.length
                if (!count) return 1
                let widest = 0
                for (const child of children) widest = Math.max(widest, child.implicitWidth)
                const capacity = Math.floor((width + spacing) / (widest + spacing))
                const rows = Math.ceil(count / Math.max(1, Math.min(3, capacity)))
                return Math.ceil(count / rows)
            }
            Repeater {
                model: card.buttons
                delegate: NotificationButton {
                    required property var modelData
                    required property int index
                    actionButton: true
                    selected: card.selected && card.actionIndex === index
                    readonly property int column: index % actions.columns
                    readonly property int rowSize: Math.max(1, Math.min(actions.columns, card.buttons.length - index + column))
                    width: (actions.width + actions.spacing) / rowSize - actions.spacing
                    text: modelData.text || modelData.identifier
                    onClicked: modelData.invoke()
                }
            }
        }
    }
}
