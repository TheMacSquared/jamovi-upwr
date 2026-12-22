#!/bin/bash
# Kopia zbudowanego LOS-stat.app z bieżącym electron/app i klientem, do prób
# kart dokumentów. Nie zmienia programu w /Applications ani w dist/.
# Dane programu (ustawienia, Dokumenty, odzyskiwanie) są w osobnym katalogu.
set -euo pipefail
cd "$(dirname "$0")/../../.."
repo="$PWD"
base="$repo/packaging/build/dist/LOS-stat.app"
work="$repo/packaging/build/karty"
app="$work/LOS-stat karty.app"
res="$app/Contents/Resources"

[ -d "$base" ] || { echo "Brak $base. Najpierw zbuduj wersję natywną (packaging/scripts/macos)."; exit 1; }
[ -f client/dist/index.html ] || { echo "Brak client/dist. Wykonaj: cd client && npm run build"; exit 1; }

mkdir -p "$work/dom/Documents" "$work/dom/Library/Application Support"
rm -rf "$app" "$work/asar"
cp -Rc "$base" "$app"

rm -rf "$res/jamovi/client"
cp -R client/dist "$res/jamovi/client"
cp version "$res/jamovi/client/version"

cp -R electron/app "$work/asar"
cp packaging/tests/karty/karty-main.js packaging/tests/karty/karty-test.js "$work/asar/"
sed -i '' 's/"main": "main.js"/"main": "karty-main.js"/' "$work/asar/package.json"
node electron/node_modules/@electron/asar/bin/asar.mjs pack "$work/asar" "$res/app.asar"
rm -rf "$work/asar"

# osobny katalog domowy serwera: ustawienia, ostatnie pliki, odzyskiwanie
printf 'HOME=%s\n' "$work/dom" >> "$res/env.conf"

codesign --force --deep --sign - "$app" 2>/dev/null
codesign --verify "$app"
git rev-parse --short HEAD > "$work/wersja"
git status --short >> "$work/wersja"
echo "OK $app"
