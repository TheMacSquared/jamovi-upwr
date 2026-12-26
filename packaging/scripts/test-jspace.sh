#!/bin/bash
# Compile a clean copy of jSpace against the packages cached by the last .jmo
# build (sf, terra, asteRisk) and run its tests. On macOS build the .jmo once
# with packaging/scripts/macos/71-jmo-jspace.sh to fill the cache.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
CACHE="$(ls -d "$ROOT"/jSpace/build/R*-* 2>/dev/null | head -1 || true)"
[ -d "$CACHE/terra" ] || { echo "Brak pakietów w jSpace/build — zbuduj raz .jmo jSpace" >&2; exit 1; }
WORK="$(mktemp -d "${TMPDIR:-/tmp}/los-jspace.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
mkdir -p "$WORK/library" "$WORK/modules" "$WORK/source" "$WORK/app/bin"
cp "$ROOT/platform/jamovi" "$WORK/app/bin/jamovi"
R CMD INSTALL --library="$WORK/library" "$ROOT/jmvcore" >"$WORK/jmvcore.log" 2>&1 \
    || { cat "$WORK/jmvcore.log"; exit 1; }
# without build/: its old copy of jSpace must not be picked up
mkdir "$WORK/source/jSpace"
for f in DESCRIPTION NAMESPACE R jamovi data inst; do
    cp -R "$ROOT/jSpace/$f" "$WORK/source/jSpace/"
done
find "$WORK/source/jSpace/R" -name '*.h.R' -delete
RLIBS="$(Rscript -e 'cat(paste(.libPaths(), collapse=.Platform$path.sep))')"
node "$ROOT/jamovi-compiler/index.js" --install "$WORK/source/jSpace" \
    --to "$WORK/modules" --home "$WORK/app" --rhome "$(R RHOME)" \
    --rlibs "$WORK/library:$CACHE:$RLIBS" \
    --assume-app-version "$(cat "$ROOT/version")" --skip-deps
Rscript - "$ROOT" "$WORK" "$CACHE" <<'RSCRIPT'
args <- commandArgs(trailingOnly = TRUE)
.libPaths(c(file.path(args[2], "library"), file.path(args[2], "modules", "jSpace", "R"),
            args[3], .libPaths()))
stopifnot(startsWith(find.package("jSpace"), normalizePath(args[2])))
testthat::test_dir(file.path(args[1], "jSpace", "tests", "testthat"),
                   reporter = "summary", stop_on_failure = TRUE)
RSCRIPT
