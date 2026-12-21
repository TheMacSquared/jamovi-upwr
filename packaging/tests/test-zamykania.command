#!/bin/bash
set -euo pipefail
export PATH="/opt/homebrew/bin:/usr/local/bin:$HOME/.docker/bin:$PATH"
cd "$(dirname "$0")/../.."
mkdir -p packaging/build
product=$(awk -F'"' '/^APP_NAME="/ {print $2}' packaging/scripts/macos/lib.sh)
case "$product" in LOS-stat|jUPWR) ;; *) echo "Nieznana nazwa aplikacji"; exit 1 ;; esac
work=$(mktemp -d "$PWD/packaging/build/quit-test.XXXXXX")
echo "Wyniki: $work"
exec > >(tee "$work/test.log") 2>&1
trap 'git status -sb' EXIT
app="$PWD/packaging/build/dist/$product.app"
snapshot() {
    ps -axww -o pid=,ppid=,comm= | awk '/\/(LOS-stat|jUPWR|jamovi-engine|python3?|los-stat-lab)$/'
}
snapshot > "$work/before"
if grep -Eq '/(LOS-stat|jUPWR|los-stat-lab)$' "$work/before"; then
    echo "Najpierw zapisz dokumenty i zamknij aplikacje LOS-stat."; exit 1
fi
bash packaging/scripts/release-check.sh --metadata-only
if [[ ${1:-} != --test-only ]]; then
    docker compose --profile main build
    git status -sb
    # Isolated Compose project, without host ports or the user's Documents.
    name="los-quit-$$"
    cat > "$work/override.yaml" <<YAML
services:
  jamovi:
    container_name: $name
    ports: !reset []
    volumes: !reset []
YAML
    dc() { docker compose -p "$name" -f docker-compose.yaml -f "$work/override.yaml" --profile main "$@"; }
    (
        trap 'dc down' EXIT
        dc up -d --no-build jamovi
        dc exec -T jamovi python3 - <<'PY'
import urllib.request,time
for _ in range(60):
    try:
        with urllib.request.urlopen("http://127.0.0.1:41337/version",timeout=2) as r:
            if r.status==200:
                print("Docker OK",r.read(100)); break
    except OSError: pass
    time.sleep(1)
else: raise SystemExit("Brak odpowiedzi serwera Docker")
PY
    )
    for phase in 10-client 20-modules 25-i18n 40-engine 30-server 50-assemble-app 55-relocate; do
        if [[ $phase == 50-assemble-app && -d "$app" ]]; then
            mv "$app" "$work/poprzedni-$product.app"
        fi
        bash "packaging/scripts/macos/$phase.sh"
        git status -sb
    done
fi
grep -E '^JAMOVI_SERVER_CMD=.* --stdin-slave$' "$app/Contents/Resources/env.conf"
codesign --verify --deep --strict "$app"
for i in 1 2 3 4 5; do
    echo "Cykl $i/5. Poczekaj na sygnał przed zamknięciem."
    snapshot > "$work/$i.before"
    if grep -F "$app/Contents/" "$work/$i.before"; then echo "Procesy z wcześniejszego buildu nadal działają."; exit 1; fi
    open -n "$app"
    for j in {1..60}; do
        snapshot > "$work/$i.running"
        parent=$(awk -v path="$app/Contents/MacOS/$product" 'substr($0,index($0,$3))==path {print $1; exit}' "$work/$i.running")
        server=$(awk -v p="$parent" '$2==p && /\/python3?$/ {print $1; exit}' "$work/$i.running")
        engines=$(awk -v p="$server" '$2==p && /\/jamovi-engine$/ {printf "%s ", $1}' "$work/$i.running")
        [[ -n "$engines" ]] && break
        sleep 1
    done
    [[ -n "$engines" ]] || { echo "Nie rozpoznano procesów. Sprawdź $work/$i.running"; exit 1; }
    echo "Electron $parent, Python $server, silniki: $engines"
    echo "Gdy arkusz będzie gotowy, zamknij testowy $product przez ⌘Q."
    while kill -0 "$parent" 2>/dev/null; do sleep 1; done
    sleep 20
    snapshot > "$work/$i.after"
    if awk -v p="$server" -v prefix="$app/Contents/" -v ids="$server $engines" '
        BEGIN {split(ids,a, " "); for(k in a) seen[a[k]]=1}
        ($1 in seen) || $2==p || index($0,prefix) {print; failed=1}
        END {exit !failed}' "$work/$i.after"; then
        echo "BŁĄD: pozostały procesy. Przerywam bez zabijania."; exit 1
    fi
    if ! awk 'FILENAME==ARGV[1] {if (/\/jamovi-engine$/) before[$1]=1; next} {delete before[$1]}
        END {for (pid in before) {print "Zniknął wcześniejszy silnik", pid; failed=1}; exit failed}' \
        "$work/$i.before" "$work/$i.after"; then
        exit 1
    fi
    echo "Cykl $i OK"
done
echo "5/5 OK"
