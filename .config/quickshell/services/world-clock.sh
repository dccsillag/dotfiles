# Format every zone at the same instant, even across a minute boundary.
now=$EPOCHSECONDS
for zone in "$@"; do
    TZ="$zone" printf '%(%a, %b %d %Y)T\n%(%H:%M)T\n' "$now" "$now"
done
