#!/usr/bin/env bash
# Build frontend lalu jalankan Cask + SQLite.
#   PORT=8080 PALAWijoHUB_DB=data/palawijohub.db scripts/run.sh
set -euo pipefail
cd "$(dirname "$0")/.."

export JAVA_HOME="${JAVA_HOME:-$HOME/.local/lib/jvm/current}"
export PATH="$JAVA_HOME/bin:$HOME/.local/bin:$PATH"

scripts/build.sh

export PORT="${PORT:-8080}"
export PALAWijoHUB_DB="${PALAWijoHUB_DB:-data/palawijohub.db}"
echo "PalawijoHub berjalan di http://127.0.0.1:$PORT (basis data: $PALAWijoHUB_DB)"
exec scala-cli run backend/project.scala backend/src shared/src --main-class palawijohub.backend.Main --server=false
