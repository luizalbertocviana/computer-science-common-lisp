#!/usr/bin/env bash
set -Eeuo pipefail

# ============================================================
# Markdown GFM -> PDF using Pandoc + Typst
#
# Mermaid diagrams are converted to SVG using Mermaid CLI.
#
# Usage:
#   ./tools/pdf.sh BOOK.md
#   ./tools/pdf.sh BOOK.md BOOK.pdf
# ============================================================

# ------------------------------------------------------------
# Input / output
# ------------------------------------------------------------

INPUT="${1:?Usage: $0 input.md [output.pdf]}"
OUTPUT="${2:-${INPUT%.*}.pdf}"

# Absolute directory containing this script
SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

# Mermaid configuration file (same directory as this script)
MERMAID_CONFIG="$SCRIPT_DIR/mermaid-config.json"

# lua filters file
LUA_FILTER="$SCRIPT_DIR/typst-layout.lua"

# ------------------------------------------------------------
# Fonts (can be overridden through environment variables)
# ------------------------------------------------------------

MAIN_FONT="${MAIN_FONT:-Noto Sans}"
MATH_FONT="${MATH_FONT:-Noto Sans Math}"
CODE_FONT="${CODE_FONT:-Noto Sans Mono}"

# ------------------------------------------------------------
# Dependency checks
# ------------------------------------------------------------

for cmd in pandoc typst mmdc python3; do
    if ! command -v "$cmd" >/dev/null 2>&1; then
        echo "Error: required command not found: $cmd" >&2
        exit 1
    fi
done

if [[ ! -f "$INPUT" ]]; then
    echo "Error: input file not found: $INPUT" >&2
    exit 1
fi

if [[ ! -f "$MERMAID_CONFIG" ]]; then
    echo "Error: Mermaid configuration not found: $MERMAID_CONFIG" >&2
    exit 1
fi

# Resolve input path before changing directories or processing it.
INPUT_DIR="$(cd -- "$(dirname -- "$INPUT")" && pwd)"
INPUT_FILE="$INPUT_DIR/$(basename -- "$INPUT")"

# ------------------------------------------------------------
# Temporary workspace
# ------------------------------------------------------------

TMPDIR_WORK="$(mktemp -d)"

trap 'rm -rf "$TMPDIR_WORK"' EXIT

PREPROCESSED="$TMPDIR_WORK/document.md"
SVG_DIR="$TMPDIR_WORK/diagrams"

mkdir -p "$SVG_DIR"

# ------------------------------------------------------------
# Mermaid preprocessing
# ------------------------------------------------------------

python3 - \
    "$INPUT_FILE" \
    "$PREPROCESSED" \
    "$SVG_DIR" \
    "$MERMAID_CONFIG" <<'PYTHON'

import pathlib
import re
import subprocess
import sys

source = pathlib.Path(sys.argv[1])
destination = pathlib.Path(sys.argv[2])
svg_dir = pathlib.Path(sys.argv[3])
mermaid_config = pathlib.Path(sys.argv[4])

text = source.read_text(encoding="utf-8")

# Match Mermaid fenced blocks using backticks or tildes.
pattern = re.compile(
    r"(?m)^(?P<indent> {0,3})"
    r"(?P<fence>`{3,}|~{3,})"
    r"[ \t]*mermaid[ \t]*\n"
    r"(?P<diagram>.*?)"
    r"^(?P=indent)(?P=fence)[ \t]*$",
    re.DOTALL | re.IGNORECASE
)

counter = 0

def convert(match):
    global counter
    counter += 1

    mermaid_file = svg_dir / f"diagram-{counter}.mmd"
    svg_file = svg_dir / f"diagram-{counter}.svg"

    mermaid_file.write_text(
        match.group("diagram"),
        encoding="utf-8"
    )

    print(f"Generating Mermaid diagram {counter}")

    subprocess.run(
        [
            "mmdc",
            "-i", str(mermaid_file),
            "-o", str(svg_file),
            "-b", "transparent",
            "-c", str(mermaid_config),
        ],
        check=True,
    )

    return f'\n![Mermaid diagram]({svg_file.as_posix()})\n'

text = pattern.sub(convert, text)

destination.write_text(text, encoding="utf-8")

print(f"Converted {counter} Mermaid diagram(s).")

PYTHON

# ------------------------------------------------------------
# Pandoc -> Typst -> PDF
# ------------------------------------------------------------

echo "Generating PDF..."

pandoc \
    --from=gfm+tex_math_dollars \
    --to=typst \
    --lua-filter="$LUA_FILTER" \
    --pdf-engine=typst \
    --standalone \
    --resource-path="$INPUT_DIR:$SVG_DIR" \
    --variable="mainfont:$MAIN_FONT" \
    --variable="mathfont:$MATH_FONT" \
    --variable="monofont:$CODE_FONT" \
    --variable="fontsize:10pt" \
    --variable="papersize:a4" \
    --variable="top=2cm" \
    --variable="bottom=2cm" \
    --variable="left=2cm" \
    --variable="right=2cm" \
    "$PREPROCESSED" \
    --output="$OUTPUT"

echo
echo "PDF successfully generated: $OUTPUT"

