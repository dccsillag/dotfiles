#!/usr/bin/env bash
# Bridge the Pulse server's effective defaults and per-stream sink assignments
# to PipeWire node names. Nothing here changes a stream's explicit routing.
export LC_ALL=C
if command -v pactl >/dev/null && sink=$(pactl get-default-sink) &&
    { [[ $1 == --output-only ]] || source=$(pactl get-default-source); }; then
    if [[ $1 == --output-only ]]; then
        printf 'pulse\n%s\n' "$sink"
        exit 0
    fi
    printf 'pulse\n%s\n%s\n' "$sink" "$source"
    pactl list short sinks
    printf '%s\n' '---'
    pactl --format=json list sink-inputs
elif command -v wpctl >/dev/null; then
    # WirePlumber's symbolic defaults resolve to PipeWire node IDs.
    echo wireplumber
    for type in SINK SOURCE; do
        description=$(wpctl inspect "@DEFAULT_AUDIO_${type}@")
        if [[ $description =~ ^id[[:space:]]+([0-9]+), ]]; then
            echo "${BASH_REMATCH[1]}"
        else
            echo
        fi
        if [[ $1 == --output-only ]]; then exit 0; fi
    done
else
    echo native
fi
