#!/usr/bin/env bash
# Print one status line for NightLight.qml. Never run alongside a daemon.
export LC_ALL=C
fail() { echo "$1"; exit 1; }
command -v redshift >/dev/null || fail 'Redshift not installed'
pgrep -u "$UID" -x redshift >/dev/null
case $? in
    0)
        # A daemon has taken over. Stop scheduling without touching its ramps.
        if [[ $1 == off ]]; then echo 'OK Off'; exit 0; fi
        fail 'Redshift already running' ;;
    1) ;;
    *) fail 'Cannot check for Redshift' ;;
esac

if [[ $1 == off ]]; then
    redshift -c /dev/null -m randr -x >/dev/null || fail 'Could not reset Redshift'
    echo 'OK Off'
    exit 0
fi

zone=$(timedatectl show --property=Timezone --value) || fail 'Cannot read system timezone'
# IANA tzdb 2026f zone.tab: signed DDMM[SS] latitude and DDDMM[SS] longitude.
location=$(awk -v zone="$zone" '
    function degrees(s, n,    d) {
        d = substr(s, 2, n) + substr(s, n+2, 2)/60 + substr(s, n+4, 2)/3600
        return substr(s, 1, 1) == "-" ? -d : d
    }
    $1 !~ /^#/ && $3 == zone && zone != "" {
        splitAt = 1 + match(substr($2, 2), /[+-]/)
        printf "%.6f:%.6f", degrees(substr($2, 1, splitAt-1), 2), degrees(substr($2, splitAt), 3)
        exit
    }
' "${BASH_SOURCE[0]%/*}/zone.tab")
[[ -n $location ]] || fail "No coordinates for ${zone:-system timezone}"

# One shot: calculate the solar period and apply it without stacking gamma ramps.
report=$(redshift -c /dev/null -m randr -l "$location" -t "6500:$1" -P -o -v) \
    || fail 'Could not apply Redshift settings'
period=$(awk '/^Period:/ { print $2 }' <<< "$report")
case $period in
    Transition) period=Twilight ;;
    Night) period=Nighttime ;;
esac
if [[ $report =~ 'Color temperature: '([0-9]+)K ]]; then
    echo "OK ${BASH_REMATCH[1]} K${period:+ ($period)}"
else
    echo 'OK Temperature unavailable'
fi
