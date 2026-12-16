#!/usr/bin/env bash
# Uji end-to-end UI dengan jsdom (Deno). Menjalankan server sementara di port 8099.
set -euo pipefail
cd "$(dirname "$0")/.."

export JAVA_HOME="${JAVA_HOME:-$HOME/.local/lib/jvm/current}"
export PATH="$JAVA_HOME/bin:$HOME/.local/bin:$PATH"

command -v deno >/dev/null || { echo "Deno tidak terpasang; uji UI dilewati."; exit 0; }

DB="$(mktemp -u /tmp/palawijohub-smoke-XXXX.db)"
LOG="$(mktemp /tmp/palawijohub-smoke-XXXX.log)"
PORT=8099 PALAWijoHUB_DB="$DB" \
  scala-cli run backend/project.scala backend/src shared/src --main-class palawijohub.backend.Main --server=false \
  >"$LOG" 2>&1 &
SERVER=$!
trap 'kill $SERVER 2>/dev/null || true; rm -f "$DB" "$DB"-* "$LOG"' EXIT

SIAP=0
for _ in $(seq 1 120); do
  if curl -sf --max-time 2 http://127.0.0.1:8099/api/health >/dev/null; then
    SIAP=1
    break
  fi
  sleep 1
done
if [ "$SIAP" -ne 1 ]; then
  echo "Server uji tidak siap dalam 120 detik."
  tail -20 "$LOG"
  exit 1
fi

PALAWijoHUB_URL=http://127.0.0.1:8099 deno run --allow-all tests/browser-smoke.mjs
