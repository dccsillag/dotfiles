#!/usr/bin/env bash
# Read only NetworkManager's cache. Keep the SSID last so spaces, colons and
# backslashes survive without trying to interpret it as a shell expression.
export LC_ALL=C.UTF-8
command -v nmcli >/dev/null || { echo 'nmcli not installed'; exit; }

if [[ $1 == profiles ]]; then
    # Profile names are editable and need not match the SSID. Look up just the
    # wireless SSID, never secrets. Prefer the most recently used saved profile.
    profiles=$(nmcli -t -f TIMESTAMP,TYPE,UUID connection show) || exit 1
    while IFS=: read -r timestamp type uuid; do
        [[ $type == 802-11-wireless || $type == wifi ]] || continue
        ssid=$(nmcli -e no -g 802-11-wireless.ssid connection show uuid "$uuid") || continue
        [[ -n $ssid && $ssid != *$'\n'* ]] && printf '%s:%s\n' "$uuid" "$ssid"
    done < <(sort -t: -k1,1nr <<< "$profiles")
    exit 0
fi

status=$(nmcli -t -e no -f TYPE,STATE,DEVICE device status) || { echo 'NetworkManager unavailable'; exit; }
# Prefer the connected interface when more than one adapter is present.
iface=
while IFS=: read -r type state name; do
    [[ $type == wifi ]] || continue
    if [[ -z $iface || $selected == unmanaged || $state == connected* ]]; then
        iface=$name
        selected=$state
    fi
    [[ $state == connected* ]] && break
done <<< "$status"
[[ -n $iface ]] || { echo 'No adapter detected'; exit; }
[[ $selected != unmanaged ]] || { echo 'Adapter unmanaged'; exit; }
radio=$(nmcli -t -f WIFI-HW,WIFI radio all) || { echo 'Radio status unavailable'; exit; }
case $radio in
    enabled:disabled) printf 'off:%s\n' "$iface" ;;
    enabled:enabled)
        printf 'on:%s\n' "$iface"
        nmcli -t -e no -f IN-USE,SIGNAL,SECURITY,BSSID,SSID device wifi list ifname "$iface" --rescan no || echo 'list-error'
        ;;
    disabled:*) echo 'Hardware blocked' ;;
    *) echo 'Radio status unavailable' ;;
esac
