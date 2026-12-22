#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
if [[ "$(uname -s)" != Darwin ]]; then
    echo 'Uruchom ten skrypt na macOS.' >&2
    exit 1
fi
command -v cargo >/dev/null || { echo 'Potrzebny jest Rust z Cargo.' >&2; exit 1; }
xcode-select -p >/dev/null
if [[ "${1:-}" == --docker ]]; then
    exec cargo run --release --locked -- --docker
fi
root=/Applications/LOS-stat.app/Contents
payload="$root/Resources/jamovi"
python="$payload/python/bin/python3"
for file in "$python" "$root/MacOS/jamovi-engine" "$root/Resources/env.conf" \
    "$payload/version" shared/client/index.html shared/server/jamovi/server/enginemanager.py; do
    [[ -f "$file" ]] || { echo "Brakuje pliku $file" >&2; exit 1; }
done
version="$(tr -d '[:space:]' < "$payload/version")"
if [[ "$version" != 28.17.0.0 ]]; then
    echo "Wymagany LOS-stat 1.6.0 z jamovi 28.17.0.0. Wykryto $version." >&2
    exit 1
fi
env -i HOME="$HOME" PATH=/usr/bin:/bin:/usr/sbin:/sbin \
    PYTHONNOUSERSITE=1 PYTHONDONTWRITEBYTECODE=1 \
    R_HOME="$payload/R" R_LIBS="$payload/modules/base/R" \
    "$python" -B test_shared.py -v
exec cargo run --release --locked

