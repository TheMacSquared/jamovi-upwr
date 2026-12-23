#!/bin/bash
# Próba na macOS: wydruk PDF przez WebKit, potem otwarcie pliku przez system.
# Wynik zapisuje się w target/macos/proba.log i target/macos/proba.pdf.
cd "$(dirname "$0")" || exit 1
app="$PWD/target/macos/LOS-stat Lab.app"
data="$(cd ../packaging/tests/manual && pwd)/los-demo-Woda.omv"
pdf="$PWD/target/macos/proba.pdf"
log=target/macos/proba.log
rm -f "$pdf"
echo 'Eksport do PDF, do dwóch minut. Nie zamykaj okna Lab export.'
target/release/examples/export "$data" "$pdf" 2>&1 | grep -v access_key | tee "$log"
if [[ -s "$pdf" ]]; then
    echo "PDF OK: $(stat -f %z "$pdf") bajtów" | tee -a "$log"
    open "$pdf"
else
    echo 'PDF: BRAK PLIKU' | tee -a "$log"
fi
echo 'Teraz Lab powinien otworzyć los-demo-Woda.omv w jednej karcie.'
open -a "$app" "$data" 2>&1 | tee -a "$log"
