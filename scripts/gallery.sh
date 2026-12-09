#!/usr/bin/env bash
# Render the gallery of the landing pages: terminal captures of the documentation examples, as SVG images.
#
#   docs/public/gallery/<name>.svg and <name>-dark.svg    generated here, never edited by hand
#
# FiNeR draws no figures: the gallery shows what the tutorial's program prints. scripts/docs_examples.sh builds the
# library (fobis, mode finer-static-gnu: gfortran, on the CPU), compiles every example of docs/examples/src against it,
# runs them and writes their outputs to docs/examples/output/ (the committed outputs: a run that differs from them
# fails the docs-examples check). Each image is a terminal window of 66 columns and at least 15 lines showing one of
# these outputs, rendered by scripts/ansi2svg.py in the documentation's colours (light and dark). Running it twice
# gives the same bytes.
#
# Usage: bash scripts/gallery.sh      (FC=/path/to/gfortran: another compiler, as for docs_examples.sh)
set -euo pipefail
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
out=$root/docs/examples/output
gallery=$root/docs/public/gallery
export CUDA_VISIBLE_DEVICES= # the gallery shows CPU runs
bash "$root/scripts/docs_examples.sh"
mkdir -p "$gallery"
rm -f -- "$gallery"/*.svg
image() { # image NAME TITLE CAPTURE...
  local name=$1 title=$2; shift 2
  local captures=()
  for id in "$@"; do captures+=("$out/$id.ansi"); done
  python3 "$root/scripts/ansi2svg.py" --theme light --cols 66 --rows 15 --title "$title" "${captures[@]}" \
          "$gallery/$name.svg"
  python3 "$root/scripts/ansi2svg.py" --theme dark --cols 66 --rows 15 --title "$title" "${captures[@]}" \
          "$gallery/$name-dark.svg"
}
image reading 'heat: reading the case file'   heat_2
image writing 'heat: writing from scratch'    heat_6
image errors  'heat: robust input'            heat_8
echo "gallery: $(ls "$gallery"/*.svg | wc -l) images in docs/public/gallery"
