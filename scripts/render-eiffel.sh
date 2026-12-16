#!/bin/sh
# From the repository root, render all views or just the numbers requested.
set -eu
renderer=${RAYGAY:-build-eiffel/raygay}
output=${OUTPUT:-build-eiffel/views}
level=${LEVEL:-ultra}
samples=${SAMPLES:-4}
scale=${SCALE:-1}
case "$level" in draft|detailed|ultra) ;; *) exit 2 ;; esac
case "$samples" in ''|*[!0-9]*|0*) exit 2 ;; esac
case "$scale" in ''|*[!0-9.]*|*.*.*) exit 2 ;; esac
case "$renderer" in /*) ;; *) renderer="$PWD/$renderer" ;; esac
case "$output" in /*) ;; *) output="$PWD/$output" ;; esac
mkdir -p "$output"
cd scenes
# RayGay resolves input by basename. Keep the driver next to the library.
driver=$(mktemp eiffel-tmp-XXXXXXXX)
trap 'rm "$driver"' EXIT
if [ "$#" -eq 0 ]; then set -- 1 2 3 4 5 6 7 8 9 10; fi
for view do
  case "$view" in [1-9]|10) ;; *) exit 2 ;; esac
  printf '%s\n' '(load "lib/eiffel-views.scm")' \
    "(render-eiffel $view '$level $samples $scale)" > "$driver"
  "$renderer" "$driver" "$output/view-$view.png"
done
