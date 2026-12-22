#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
export PATH="/opt/homebrew/bin:/usr/local/bin:$HOME/.cargo/bin:$PATH"
command -v cargo >/dev/null || { echo "Brakuje Cargo. Zainstaluj Rust (brew install rust)."; exit 1; }
exec cargo run --locked
