#!/bin/bash
# Pack "LOS-stat Lab.app" (package_macos_app.sh) into a disk image and check it.
# Uses "diskutil image", which replaces the deprecated hdiutil verbs.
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
mkdir "$mount"
attached=
eject() {
    [[ -n "$attached" ]] || return 0
    # Spotlight may hold a new volume for a moment.
    for _ in 1 2 3 4 5; do
        if diskutil eject "$mount" >/dev/null 2>&1; then
            attached=
            return 0
        fi
        sleep 2
    done
    echo "Nie udało się wysunąć obrazu: $mount" >&2
    return 1
}
# Never delete the folder while the image is still mounted in it.
trap 'eject && rm -rf "$stage"' EXIT

# diskutil cannot pack a folder: fill an empty image, then compress it.
echo "Kopiowanie programu do obrazu..."
size=$(( $(du -sm "$app" | cut -f1) * 5 / 4 + 200 ))
diskutil image create blank --format RAW --size "${size}MiB" \
    --volumeName "LOS-stat Lab $version" "$stage/raw.dmg"
diskutil image attach --mountOptions nobrowse --mountPoint "$mount" "$stage/raw.dmg" >/dev/null
attached=1
cp -R "$app" "$mount/"
ln -s /Applications "$mount/Applications"
eject

echo "Kompresja..."
diskutil image create from --format UDZO "$stage/raw.dmg" "$stage/$dmg"
rm "$stage/raw.dmg"

echo "Kontrola..."
hdiutil verify -quiet "$stage/$dmg"
diskutil image attach --readOnly --mountOptions nobrowse --mountPoint "$mount" "$stage/$dmg" >/dev/null
attached=1
codesign --verify --deep --strict "$mount/$app"
diff -rq "$app" "$mount/$app"
[[ "$(readlink "$mount/Applications")" == /Applications ]]
eject

# An earlier image is replaced only by one that passed the checks.
mv -f "$stage/$dmg" "$dmg"
shasum -a 256 "$dmg" | tee "$dmg.sha256"
ls -lh "$dmg"
echo "GOTOWE: $PWD/$dmg"
