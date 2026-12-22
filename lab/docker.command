#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
export PATH="/opt/homebrew/bin:/usr/local/bin:$HOME/.cargo/bin:$PATH"
command -v cargo >/dev/null || { echo "Brakuje Cargo. Zainstaluj Rust (brew install rust)."; exit 1; }
image=$(awk '/image: jupwr\/jupwr:/ {print $2; exit}' ../docker-compose.yaml)
if [[ "$(docker inspect --format '{{.Image}}' jamovi)" != "$(docker image inspect --format '{{.Id}}' "$image")" || -z "$image" ]]; then
    echo "Sprawdź kontener jamovi w latest. Oczekiwany obraz $image."
    exit 1
fi
docker inspect --format '{{.State.Running}}' jamovi | grep -qx true
curl -fsS --noproxy localhost --max-time 10 http://localhost:41337/ >/dev/null
exec cargo run -- --docker
