#!/bin/zsh
set -eu
cd "${0:A:h}"
export PATH="$HOME/.cargo/bin:/opt/homebrew/bin:/usr/local/bin:$PATH"
curl -fsS --noproxy localhost --max-time 5 http://localhost:41337/version || { echo "Uruchom serwer LOS-stat na localhost:41337."; exit 1; }
echo
echo 'Prototyp kart Lab. Używaj danych testowych. Przed zamknięciem okna zapisz dokumenty.'
set -o pipefail
mkdir -p target
log=$(mktemp "$PWD/target/tabs.XXXXXX")
echo "Raport układu kart: $log"
cargo run --offline --example tabs --features tauri/unstable 2>&1 | awk -v reportFile="$log" '
    {print; fflush()}
    /^Lab UI [0-9]+ "layout / || /^Lab: karta [0-9]+, okno [0-9]+ -> [0-9]+$/ {print >> reportFile; fflush(reportFile)}
'
