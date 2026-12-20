#!/bin/bash
# Record the README demo GIFs for list-manager.
# Needs: a graphical Emacs, Xvfb (xvfb-run), and ImageMagick (import, convert).
# Usage: scripts/make-gifs.sh            (run from anywhere in the repository)
#        EMACS=emacs-lucid scripts/make-gifs.sh
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
package="$here/../list-manager.el"
out="$here/../images"
emacs_bin="${EMACS:-emacs}"
rm -rf "$here/frames"
xvfb-run -a -s "-screen 0 1000x540x24" "$emacs_bin" -Q --no-splash \
  -fn "DejaVu Sans Mono-15" -g 84x19+0+0 \
  --eval '(progn (tool-bar-mode -1) (menu-bar-mode -1) (scroll-bar-mode -1) (set-fringe-mode 8))' \
  -l "$package" -l "$here/demo.el"
mkdir -p "$out"
for name in $(ls "$here/frames" | sed 's/-[0-9][0-9]-[0-9]*\.png$//' | sort -u); do
  args=()
  for frame in "$here/frames/$name"-*.png; do
    delay="$(basename "$frame" .png | sed 's/.*-0*\([0-9]\+\)$/\1/')"
    args+=(-delay "$delay" "$frame")
  done
  convert -loop 0 "${args[@]}" -layers Optimize "$out/$name.gif"
done
rm -rf "$here/frames"
