#!/usr/bin/env bash
# A single snapshot for the bar and system panel. No persistent state.
# Read the aggregate and logical CPUs together. Keep kernel IDs across hotplug.
cores=
while read -r id user nice system idle wait irq softirq steal _; do
    [[ $id == cpu* ]] || break
    active=$((user + nice + system + irq + softirq + steal))
    ticks=$((active + idle + wait))
    if [[ $id == cpu ]]; then
        busy=$active total=$ticks
    else
        printf -v entry '"%s":{"busy":%d,"total":%d}' "$id" "$active" "$ticks"
        cores+="${cores:+,}$entry"
    fi
done < /proc/stat

while read -r key value _; do
    case $key in
        MemTotal:)     mem=$value ;;
        MemAvailable:) available=$value ;;
        SwapTotal:)    swap=$value ;;
        SwapFree:)     free=$value ;;
    esac
done < /proc/meminfo

# hwmon numbers can change between boots. Match EWW_TEMPS.CORETEMP_PACKAGE_ID_0.
temp=null
for device in /sys/class/hwmon/hwmon*; do
    [[ -r $device/name && $(<"$device/name") == coretemp ]] || continue
    for label in "$device"/temp*_label; do
        [[ -r $label && $(<"$label") == 'Package id 0' ]] || continue
        read -r temp < "${label%_label}_input" || temp=null
        break 2
    done
done

# Count physical interfaces only, so VPN and bridge traffic isn't counted twice.
rx=0 tx=0 links=
for net in /sys/class/net/*; do
    [[ -e $net/device ]] || continue
    read -r index < "$net/ifindex" || continue
    read -r received < "$net/statistics/rx_bytes" || continue
    read -r sent < "$net/statistics/tx_bytes" || continue
    ((rx += received, tx += sent))
    links+="$index,"
done

battery=/sys/class/power_supply/BAT0
capacity=null
status=Unknown
if [[ -r $battery/capacity && -r $battery/status ]]; then
    read -r capacity < "$battery/capacity" || capacity=null
    read -r status < "$battery/status" || status=Unknown
fi

printf '{"busy":%d,"total":%d,"cores":{%s},"mem":%d,"available":%d,"swap":%d,"free":%d,"temp":%s,"capacity":%s,"status":"%s","rx":%d,"tx":%d,"links":"%s"}\n' \
    "$busy" "$total" "$cores" "$mem" "$available" "$swap" "$free" "$temp" "$capacity" "$status" "$rx" "$tx" "$links"
