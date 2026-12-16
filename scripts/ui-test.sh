#!/usr/bin/env bash
# Uji alur antarmuka sungguhan (jsdom): menjalankan app.js terhadap server yang hidup.
#   1) scripts/run.sh   (terminal lain)
#   2) scripts/ui-test.sh
# Perlu Node + npm (jsdom dipasang lokal di tests/.uitest).
set -euo pipefail
cd "$(dirname "$0")/.."

command -v node >/dev/null || { echo "Node tidak terpasang; uji UI dilewati."; exit 0; }
command -v npm  >/dev/null || { echo "npm tidak terpasang; uji UI dilewati."; exit 0; }

DIR="tests/.uitest"
if [ ! -d "$DIR/node_modules/jsdom" ]; then
  echo "Memasang jsdom di $DIR ..."
  mkdir -p "$DIR"
  (cd "$DIR" && npm install jsdom --silent)
fi

export PALAWijoHUB_URL="${PALAWijoHUB_URL:-http://127.0.0.1:8080}"
ln -sfn "$(pwd)/tests/ui-flow.mjs" "$DIR/ui-flow.mjs"
(cd "$DIR" && node ui-flow.mjs)
