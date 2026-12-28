#!/usr/bin/env bash

# List only the folders you care about
# DIRS=(
#     "$HOME/Documents"
#     "$HOME/Books"
#     "$HOME/Downloads"
# )
DIRS=(
    "$HOME"
)

# file=$(fd --type f . "${DIRS[@]}" | rofi -dmenu -i -matching fuzzy -p "Open file")
file=$(fd --type f \
    -e pdf -e epub -e djvu -e mobi \
    -e txt -e md \
    -e docx -e odt -e xlsx -e csv \
    -E "README.md" -E "README.txt" -E "readme.md" -E "readme.txt" \
    -E "LICENSE.md" -E "LICENSE.txt" -E "license.md" -E "license.txt" \
    . "${DIRS[@]}" | rofi -dmenu -i -sort -sorting-method fzf -matching normal -p "Open file")

if [ -n "$file" ]; then
    setsid xdg-open "$file" >/dev/null 2>&1 &
fi
