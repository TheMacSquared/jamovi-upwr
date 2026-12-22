#!/bin/bash
# Test natywny kart dokumentów na macOS. Dwuklik uruchamia próbę automatyczną
# (około 3 minut, okna otwierają się i zamykają same), a po niej, na życzenie,
# ten sam program do prób ręcznych z packaging/tests/karty/instrukcja.md.
set -uo pipefail
export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
cd "$(dirname "$0")/../.."
work="$PWD/packaging/build/karty"
app="$work/LOS-stat karty.app"
[ -d "$app" ] || bash packaging/tests/karty/przygotuj.sh || exit 1

export LOS_KARTY_DOM="$work/dom"
mkdir -p "$LOS_KARTY_DOM/Documents"
if [ "${1:-}" != --recznie ]; then
    export LOS_KARTY_WYNIKI="$work/wyniki-$(date +%Y%m%d-%H%M%S)"
    mkdir -p "$LOS_KARTY_WYNIKI"
    cp "$work/wersja" "$LOS_KARTY_WYNIKI/"
    echo "Nie używaj klawiatury ani myszy w oknach testu. Wyniki: $LOS_KARTY_WYNIKI"
    "$app/Contents/MacOS/LOS-stat" > "$LOS_KARTY_WYNIKI/program.log" 2>&1
    code=$?
    # program kończy się kodem 0 także przy nieudanych sprawdzeniach
    if [ $code = 0 ] && ! grep -q '"failed":0}' "$LOS_KARTY_WYNIKI/wynik.json" 2>/dev/null; then code=1; fi
    echo "Kod wyjścia testu: $code" | tee -a "$LOS_KARTY_WYNIKI/wynik.log"
    cat "$LOS_KARTY_WYNIKI/wynik.log"
    unset LOS_KARTY_WYNIKI
    read -r -p "Otworzyć program do prób ręcznych? [t/N] " reply
    [ "$reply" = t ] || exit $code
fi
"$app/Contents/MacOS/LOS-stat" > "$work/recznie.log" 2>&1
