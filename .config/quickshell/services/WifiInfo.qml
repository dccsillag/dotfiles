import QtQuick
import Quickshell
import Quickshell.Io
import "Wifi.js" as Wifi

Item {
    id: info
    required property bool browsing
    readonly property string script: Quickshell.shellPath("services/wifi.sh")
    property var snapshot: ({ error: "Checking Wi-Fi…", networks: [] })
    property var profiles: new Map()
    readonly property var networks: snapshot.networks
    readonly property bool available: !!snapshot.iface
    readonly property bool powered: !!snapshot.powered
    readonly property bool busy: operation.running || creating
    readonly property bool loadingProfiles: saved.running
    property bool creating: false
    property bool disconnecting: false
    property string retrySsid: ""
    signal created()
    signal passwordNeeded(string ssid)
    property string pending: ""
    property string failure: ""
    readonly property string summary: {
        if (disconnecting) return "Disconnecting from " + pending + "…"
        if (busy) return pending ? "Connecting to " + pending + "…" : powered ? "Turning off…" : "Turning on…"
        if (snapshot.error) return snapshot.error
        if (!powered) return "Off"
        const current = networks[0]
        return current?.active ? current.ssid + " · " + current.signal + "%" : "Not connected"
    }

    // Only refresh cached access points while the popup exists. Saved SSIDs
    // are resolved separately, once per visit, not on each signal update.
    Timer {
        interval: 4000; running: true; repeat: true; triggeredOnStart: true
        onTriggered: if (!status.running) status.running = true
    }
    Process {
        id: status
        command: ["bash", info.script]
        stdout: StdioCollector {
            onStreamFinished: {
                const next = Wifi.status(text)
                if (JSON.stringify(next) !== JSON.stringify(info.snapshot)) info.snapshot = next
            }
        }
    }
    readonly property bool needProfiles: browsing && available && powered
    readonly property bool scanning: needProfiles && scan.running
    property bool scanFailed: false
    onNeedProfilesChanged: {
        if (!needProfiles) return
        saved.running = true
        scanFailed = false
        scan.running = true
    }
    // Unlike `wifi rescan`, `wifi list --rescan yes` waits for results.
    // Re-read the cache afterwards using the usual adapter and radio checks.
    Process {
        id: scan
        command: ["nmcli", "--wait", "15", "-g", "SIGNAL", "device", "wifi", "list",
                  "ifname", info.snapshot.iface ?? "", "--rescan", "yes"]
        onExited: code => {
            info.scanFailed = code !== 0
            status.running = true
        }
    }
    Process {
        id: saved
        command: ["bash", info.script, "profiles"]
        stdout: StdioCollector { onStreamFinished: info.profiles = Wifi.saved(text) }
        onExited: code => {
            if (code && info.browsing && info.powered) info.failure = "Could not read saved networks"
        }
    }

    function toggleRadio() {
        if (!available || busy) return
        pending = ""
        failure = ""
        operation.command = ["nmcli", "radio", "wifi", powered ? "off" : "on"]
        operation.running = true
    }
    function leave(ssid) {
        if (busy || !powered || !networks.some(n => n.active && n.ssid === ssid)) return
        failure = ""
        pending = ssid
        disconnecting = true
        // Disconnect just this interface. Leave Wi-Fi powered and profiles intact.
        operation.command = ["nmcli", "--wait", "15", "device", "disconnect", snapshot.iface]
        operation.running = true
    }
    function join(ssid) {
        const network = networks.find(n => n.ssid === ssid)
        if (busy || !powered || !network || network.active) return
        const uuid = profiles.get(ssid)
        if (!uuid) return
        // Saved profiles keep their existing NetworkManager settings and secrets.
        pending = ssid
        failure = ""
        operation.command = ["nmcli", "--wait", "25", "connection", "up", "uuid", uuid, "ifname", snapshot.iface]
        operation.running = true
    }
    function submit(request, password) {
        if (busy || loadingProfiles) return
        const network = networks.find(n => n.ssid === request.ssid)
        if (!powered || snapshot.iface !== request.iface || !network || network.active
                || network.security !== request.security || network.bssid !== request.bssid
                || profiles.get(request.ssid) !== request.uuid || network.mode === "unsupported") {
            failure = "Network changed. Go back and select it again."
            return
        }
        const secured = network.mode === "personal"
        if (secured && (!password || /[\x00-\x1f\x7f]/.test(password))) {
            failure = "Enter a single-line password."
            return
        }
        const security = !secured ? "open" : network.security === "WPA3" ? "sae" : "wpa-psk"
        const args = ["bash", Quickshell.shellPath("services/wifi-connect.sh"),
                      snapshot.iface, network.ssid, network.bssid, security]
        if (request.uuid) args.push(request.uuid)
        pending = network.ssid
        failure = ""
        creating = true
        operation.command = args
        operation.stdinEnabled = secured
        operation.running = true
        if (secured) {
            // Exactly one named secret, with EOF delimiting this attempt.
            operation.write("802-11-wireless-security.psk:" + password + "\n")
            operation.stdinEnabled = false
        }
    }
    Process {
        id: operation
        onExited: code => {
            const submitted = info.creating
            const ssid = info.pending
            info.creating = false
            info.pending = ""
            status.running = true
            if (info.disconnecting) {
                info.disconnecting = false
                if (code) info.failure = "Could not disconnect from " + ssid + "."
                return
            }
            if (submitted && info.needProfiles) saved.running = true
            if (!code || code === 21) {
                if (info.retrySsid === ssid) info.retrySsid = ""
                if (code === 21) info.failure = "Connected, but NetworkManager could not save the profile."
                if (submitted) info.created()
                return
            }
            if (!ssid) { info.failure = "Could not switch Wi-Fi"; return }
            const network = info.networks.find(n => n.ssid === ssid)
            if (code === 20) info.failure = "Could not create a temporary Wi-Fi profile."
            else if (code === 3) info.failure = "Connection to " + ssid + " timed out."
            else if (code === 10) info.failure = "Network or profile no longer available."
            else if (code === 8) info.failure = "NetworkManager is not running."
            else info.failure = "Could not connect to " + ssid + "."
            if (!submitted && network?.mode === "personal" && (code === 3 || code === 4)) {
                info.retrySsid = ssid
                info.passwordNeeded(ssid)
            }
        }
    }
}
