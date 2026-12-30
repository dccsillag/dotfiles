#!/usr/bin/env bash
# Find the first NVIDIA display controller without initializing the driver.
# Query that same PCI address, not whichever device NVIDIA numbers first.
export LC_ALL=C
shopt -s nullglob
for device in /sys/bus/pci/devices/*; do
    read -r vendor 2>/dev/null < "$device/vendor" || continue
    [[ $vendor == 0x10de ]] || continue
    read -r class < "$device/class" || continue
    [[ $class == 0x03* ]] || continue

    # Even a management query can wake a runtime-suspended GPU.
    if [[ -e $device/power/runtime_status ]]; then
        read -r power < "$device/power/runtime_status" || power=unknown
        case $power in
            active|unsupported) ;;
            suspended) echo '{"state":"asleep"}'; exit ;;
            *) echo '{"state":"unavailable"}'; exit ;;
        esac
    fi

    fields='^([0-9]+), *([0-9]+), *([0-9]+)$'
    if result=$(timeout -k 0.25s 1.5s nvidia-smi --id="${device##*/}" \
            --query-gpu=utilization.gpu,memory.used,memory.total \
            --format=csv,noheader,nounits 2>/dev/null) && [[ $result =~ $fields ]]; then
        load=${BASH_REMATCH[1]} used=${BASH_REMATCH[2]} total=${BASH_REMATCH[3]}
        if ((load <= 100 && used <= total && total > 0)); then
            printf '{"state":"active","load":%d,"usedMiB":%d,"totalMiB":%d}\n' "$load" "$used" "$total"
            exit
        fi
    fi
    echo '{"state":"unavailable"}'
    exit
done
echo '{"state":"absent"}'
