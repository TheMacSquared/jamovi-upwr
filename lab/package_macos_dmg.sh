#!/bin/bash
# Pack "LOS-stat Lab.app" (package_macos_app.sh) into a disk image and check it.
#   bash package_macos_dmg.sh [folder with the app]
set -euo pipefail
cd "$(dirname "$0")"
cd "${1:-target/macos}"
app='LOS-stat Lab.app'
version="$(plutil -extract CFBundleShortVersionString raw "$app/Contents/Info.plist")"
dmg="LOS-stat-Lab-$version-arm64.dmg"
codesign --verify --deep --strict "$app"

stage="$(mktemp -d "$PWD/dmg.XXXXXX")"
mount="$stage/mnt"
trap 'hdiutil detach "$mount" >/dev/null 2>&1 || true; rm -rf "$stage"' EXIT
mkdir -p "$stage/files" "$mount"
cp -cR "$app" "$stage/files/"
ln -s /Applications "$stage/files/Applications"

echo "Pakowanie $dmg, kilka minut..."
rm -f "$dmg" "$dmg.sha256"
hdiutil create -volname "LOS-stat Lab $version" -srcfolder "$stage/files" \
    -fs HFS+ -format UDZO "$dmg"
hdiutil verify "$dmg"
hdiutil attach "$dmg" -nobrowse -readonly -mountpoint "$mount" >/dev/null
codesign --verify --deep --strict "$mount/$app"
cmp "$mount/$app/Contents/MacOS/los-stat-lab" "$app/Contents/MacOS/los-stat-lab"
hdiutil detach "$mount" >/dev/null
shasum -a 256 "$dmg" | tee "$dmg.sha256"
ls -lh "$dmg"
echo "GOTOWE: $PWD/$dmg"
