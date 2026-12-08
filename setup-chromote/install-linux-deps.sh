#!/usr/bin/env bash
# Usage: install-linux-deps.sh <path to chrome binary>
#
# Installs system libraries for Chrome on Debian/Ubuntu, but only if the binary
# has unresolved shared libraries, and fails with the missing library names if
# installing the packages in linux-deps.txt doesn't fix that.
set -euo pipefail

binary="$1"
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

missing_libs() {
  ldd "$binary" 2>/dev/null | awk '/not found/ {print $1}' | sort -u
}

missing="$(missing_libs)"
if [ -z "$missing" ]; then
  echo "All shared libraries needed by Chrome are already available."
  exit 0
fi

echo "Chrome is missing shared libraries:"
echo "$missing" | sed 's/^/  /'

if ! command -v apt-get >/dev/null 2>&1; then
  echo "::error::apt-get is not available. Install the packages providing the libraries above, or set install-deps: false."
  exit 1
fi

sudo_cmd=""
if [ "$(id -u)" -ne 0 ]; then sudo_cmd="sudo"; fi

$sudo_cmd apt-get update -qq

pkgs=()
while read -r pkg; do
  case "$pkg" in ''|'#'*) continue ;; esac
  # Some packages were renamed with a t64 suffix (Ubuntu 24.04 and Debian 13)
  if apt-cache show "${pkg}t64" >/dev/null 2>&1; then pkg="${pkg}t64"; fi
  pkgs+=("$pkg")
done < "$here/linux-deps.txt"

echo "Installing: ${pkgs[*]}"
$sudo_cmd apt-get install -y -qq --no-install-recommends "${pkgs[@]}"

missing="$(missing_libs)"
if [ -n "$missing" ]; then
  echo "::error::Chrome still has unresolved shared libraries after installing the packages in linux-deps.txt: $(echo "$missing" | tr '\n' ' '). Please report this at https://github.com/rstudio/chromote/issues so that linux-deps.txt can be updated."
  exit 1
fi
