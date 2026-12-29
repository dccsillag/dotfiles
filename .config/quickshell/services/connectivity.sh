#!/usr/bin/env bash
# Use local NetworkManager state only. Never rescan Wi-Fi or query a public IP service.
export LC_MESSAGES=C
interface= name= kind= gateway= signal= ip=
active=$(nmcli -t -e no -f TYPE,DEVICE,NAME connection show --active) || exit 1
while IFS=: read -r type device profile; do
    case $type in
        802-11-wireless|wifi|802-3-ethernet|ethernet|gsm|cdma)
            # Prefer a connection with a gateway over a local-only secondary adapter.
            [[ -n $device && -z $gateway ]] || continue
            interface=$device
            name=$profile
            kind=$type
            gateway=$(nmcli -g IP4.GATEWAY device show "$device")
            ;;
    esac
done <<< "$active"

case $kind in
    802-11-wireless|wifi)
        label=Wi-Fi
        while IFS=: read -r used strength ssid; do
            [[ $used == '*' ]] || continue
            name=${ssid:-$name}
            signal=$strength%
            break
        done < <(nmcli -t -e no -f IN-USE,SIGNAL,SSID device wifi list ifname "$interface" --rescan no)
        ;;
    802-3-ethernet|ethernet) label=Ethernet ;;
    gsm|cdma) label=Mobile ;;
    *) label=Disconnected ;;
esac
if [[ -n $interface ]]; then
    ip=$(nmcli -g IP4.ADDRESS device show "$interface")
    ip=${ip%%/*}
fi
printf '%s\n' "$label" "$name" "$signal" "${ip:-—}"
