#!/bin/zsh
set -eo pipefail
cd "${0:A:h}"
export PATH="$HOME/.cargo/bin:/opt/homebrew/bin:/usr/local/bin:$PATH"
echo 'Test Lab zajmie dwa okna. Nie edytuj arkuszy podczas próby.'
curl -fsS --max-time 4 http://localhost:41337/version || { echo 'Brak serwera na localhost:41337'; exit 1; }
echo
log=$(mktemp "$PWD/target/transfer.XXXXXX")
echo "Raport: $log"
cargo run --offline --example transfer --features tauri/unstable 2>&1 | tee "$log"
grep -qx 'PASS 40' "$log" || { echo 'Próba nieukończona'; exit 1; }
