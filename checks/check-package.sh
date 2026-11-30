#!/usr/bin/env bash
set -euo pipefail

package_dir="."
if [[ "$#" -ge 1 ]]; then
  package_dir="$1"
fi
package_dir="$(cd "$package_dir" && pwd)"
scratch_dir="$(mktemp -d /tmp/qwixxcalc-check.XXXXXX)"
trap 'rm -rf "$scratch_dir"' EXIT

(cd "$scratch_dir" && R CMD build "$package_dir")
archive="$(find "$scratch_dir" -maxdepth 1 -type f -name '*.tar.gz' -print -quit)"
if [[ -z "$archive" ]]; then
  echo "R CMD build did not create a source archive." >&2
  exit 1
fi

(cd "$scratch_dir" && R CMD check --no-manual "$archive")