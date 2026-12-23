#!/bin/bash
# Build "LOS-stat Lab.app": the Lab program with its own server, Python and R.
# The runtime is copied from a relocated LOS-stat.app (55-relocate.sh); that
# app is only read. Run after "npm run build" in client.
#   bash package_macos_app.sh [path/to/LOS-stat.app [output folder]]
set -euo pipefail
cd "$(dirname "$0")"
source_app="${1:-/Applications/LOS-stat.app}"
from="$source_app/Contents"
out="${2:-target/macos}"
app="$out/LOS-stat Lab.app"
to="$app/Contents"
version="$(awk -F'"' '/^version/ {print $2; exit}' Cargo.toml)"

for file in "$from/MacOS/jamovi-engine" "$from/Resources/env.conf" \
    "$from/Resources/jamovi/python/bin/python3" "$from/Resources/jamovi/R/bin/R"; do
    [[ -e "$file" ]] || { echo "Brakuje pliku $file" >&2; exit 1; }
done
if ! cmp -s ../version "$from/Resources/jamovi/version"; then
    echo "Wersja jamovi w $source_app nie zgadza się z plikiem version." >&2
    exit 1
fi

"$from/Resources/jamovi/python/bin/python3" -I -B prepare_shared.py
MACOSX_DEPLOYMENT_TARGET=12.0 cargo build --release --locked

rm -rf "$app"
mkdir -p "$to/MacOS" "$to/Resources"
cp target/release/los-stat-lab "$to/MacOS/los-stat-lab"
cp "$from/MacOS/jamovi-engine" "$to/MacOS/"
cp "$from/Resources/env.conf" "$to/Resources/"
# -c shares the blocks on APFS, so the copy is quick and takes no space here.
cp -cR "$from/Resources/jamovi" "$to/Resources/jamovi"
cp -R shared "$to/Resources/shared"
cp ../LICENSE.md "$to/Resources/"

# An icns file may hold a PNG as it is; ic07 is the 128 px entry.
"$from/Resources/jamovi/python/bin/python3" -I -B - icons/icon.png "$to/Resources/icon.icns" <<'EOF'
import struct, sys
png = open(sys.argv[1], 'rb').read()
assert png[16:24] == struct.pack('>II', 128, 128)
with open(sys.argv[2], 'wb') as f:
    f.write(b'icns' + struct.pack('>I', len(png) + 16))
    f.write(b'ic07' + struct.pack('>I', len(png) + 8) + png)
EOF

# App Transport Security would block the plain HTTP of our local server.
cat > "$to/Info.plist" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
<key>CFBundleExecutable</key><string>los-stat-lab</string>
<key>CFBundleIdentifier</key><string>pl.upwr.losstat.lab</string>
<key>CFBundleName</key><string>LOS-stat Lab</string>
<key>CFBundleDisplayName</key><string>LOS-stat Lab</string>
<key>CFBundleIconFile</key><string>icon.icns</string>
<key>CFBundlePackageType</key><string>APPL</string>
<key>CFBundleInfoDictionaryVersion</key><string>6.0</string>
<key>CFBundleShortVersionString</key><string>$version</string>
<key>CFBundleVersion</key><string>$version</string>
<key>CFBundleDevelopmentRegion</key><string>pl</string>
<key>CFBundleDocumentTypes</key><array><dict>
<key>CFBundleTypeName</key><string>Dokument LOS-stat lub plik danych</string>
<key>CFBundleTypeRole</key><string>Editor</string>
<key>LSHandlerRank</key><string>Alternate</string>
<key>CFBundleTypeExtensions</key><array>
<string>omv</string><string>omt</string><string>csv</string><string>tsv</string>
<string>txt</string><string>json</string><string>ods</string><string>xlsx</string>
<string>sav</string><string>zsav</string><string>por</string>
<string>rdata</string><string>rds</string><string>dta</string>
<string>xpt</string><string>sas7bdat</string><string>jasp</string>
</array></dict></array>
<key>LSMinimumSystemVersion</key><string>12.0</string>
<key>NSHighResolutionCapable</key><true/>
<key>NSAppTransportSecurity</key><dict>
<key>NSAllowsLocalNetworking</key><true/>
<key>NSExceptionDomains</key><dict>
<key>127.0.0.1</key><dict><key>NSExceptionAllowsInsecureHTTPLoads</key><true/></dict>
<key>localhost</key><dict><key>NSExceptionAllowsInsecureHTTPLoads</key><true/></dict>
</dict></dict>
</dict></plist>
EOF
plutil -lint "$to/Info.plist"

# Ad-hoc signature, no certificate. The copied binaries keep their own.
codesign --force --sign - "$to/MacOS/los-stat-lab"
codesign --force --sign - "$app"
codesign --verify --deep --strict "$app"
du -sh "$app"
echo "OK: $app"
