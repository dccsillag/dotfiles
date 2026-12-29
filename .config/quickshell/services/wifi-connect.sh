#!/usr/bin/env bash
# A submitted password arrives as a single nmcli passwd-file record on stdin.
# Never use --ask: readline can prefill an old secret before reading the pipe.
set -eu
export LC_ALL=C.UTF-8
iface=$1 ssid=$2 bssid=$3 security=$4 uuid=${5-}

# For a new network, use an isolated, non-autoconnecting profile per attempt.
# Never remove or recreate an existing user profile on a password retry.
new=false
if [[ -z $uuid ]]; then
    new=true
    read -r uuid < /proc/sys/kernel/random/uuid
    user=$(id -un)
    options=()
    case $security in
        open) ;;
        wpa-psk|sae) options=(wifi-sec.key-mgmt "$security") ;;
        *) exit 2 ;;
    esac
    nmcli --wait 10 connection add save no type wifi ifname "$iface" con-name "$ssid" \
        ssid "$ssid" autoconnect no connection.uuid "$uuid" connection.permissions "user:$user" \
        "${options[@]}" </dev/null >/dev/null || exit 20
    trap 'nmcli --wait 5 connection delete uuid "$uuid" </dev/null >/dev/null || :' EXIT
    trap 'exit 143' TERM INT
fi

args=(connection up uuid "$uuid" ifname "$iface" ap "$bssid")
if [[ $security == open ]]; then
    nmcli --wait 40 "${args[@]}" >/dev/null
else
    # nmcli reopens the path. Give it a real pipe even when the launcher
    # uses a socket for this script's stdin (which cannot be reopened).
    cat | nmcli --wait 40 "${args[@]}" passwd-file /dev/stdin >/dev/null
fi

if $new; then
    # A normal (non-temporary) modification commits the in-memory connection.
    # If saving fails, keep the working connection alive for this session.
    trap - EXIT TERM INT
    nmcli --wait 10 connection modify uuid "$uuid" connection.autoconnect yes </dev/null >/dev/null || exit 21
fi
