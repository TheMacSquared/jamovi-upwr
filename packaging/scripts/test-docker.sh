#!/usr/bin/env bash
# Run the server tests (pytest) and the scatr tests (testthat, including the
# syntax-equivalence tests) inside the Docker image of the distribution.
#
#   packaging/scripts/test-docker.sh            # the image as built
#   packaging/scripts/test-docker.sh --source   # server/ from the checkout
#                                               # mounted over the image's
#
# Build the image first: docker compose --profile main build
# --source tests Python changes without a rebuild; scatr is always tested as
# installed in the image (R changes need the rebuild). Extra arguments go to
# pytest, e.g. -k formula.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
IMAGE="$(sed -n 's/^ *image: *\(jupwr\/jupwr:[^ ]*\).*/\1/p' "$ROOT/docker-compose.yaml" | head -n 1)"
SERVER=/usr/lib/jamovi/server/jamovi

MOUNTS=()
if [[ "${1:-}" == "--source" ]]; then
    shift
    MOUNTS+=(-v "$ROOT/server/jamovi/server:$SERVER/server:ro"
             -v "$ROOT/server/jamovi/tests:$SERVER/tests:ro")
fi

if ! docker image inspect "$IMAGE" >/dev/null 2>&1; then
    echo "No image $IMAGE: run 'docker compose --profile main build' first." >&2
    exit 1
fi

echo "== server (pytest) in $IMAGE"
docker run --rm ${MOUNTS[@]+"${MOUNTS[@]}"} \
    -e JAMOVI_RECOVERY_PATH=/tmp/jupwr-test-recovery \
    -e PYTHONDONTWRITEBYTECODE=1 \
    --entrypoint /bin/sh "$IMAGE" -c \
    "cd /usr/lib/jamovi/server && python3 -m pytest jamovi/tests -q -p no:cacheprovider $*"

echo "== scatr (testthat) in $IMAGE"
# CI=true: vdiffr snapshots render without comparing (see plots/CLAUDE.md)
docker run --rm \
    -v "$ROOT/plots/tests/testthat:/scatr-tests:ro" \
    -e CI=true \
    --entrypoint /bin/sh "$IMAGE" -c '
        cp -R /scatr-tests /tmp/scatr-tests && cd /tmp/scatr-tests &&
        Rscript -e "
            .libPaths(c(\"/usr/lib/jamovi/modules/scatr/R\",
                        \"/usr/lib/jamovi/modules/base/R\", .libPaths()))
            library(testthat); library(scatr)
            r <- as.data.frame(test_dir(\".\", reporter = \"summary\",
                                        stop_on_failure = FALSE, load_package = \"none\"))
            bad <- r[r\$failed > 0 | r\$error, c(\"file\", \"test\")]
            cat(sprintf(\"scatr: %d tests, %d failed\n\", nrow(r), nrow(bad)))
            if (nrow(bad) > 0) { print(bad); quit(status = 1) }"'
