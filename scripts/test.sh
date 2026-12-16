#!/usr/bin/env bash
# Unit + integrasi: logika murni, transisi UI, perender, SQLite, hak akses.
set -euo pipefail
cd "$(dirname "$0")/.."

export JAVA_HOME="${JAVA_HOME:-$HOME/.local/lib/jvm/current}"
export PATH="$JAVA_HOME/bin:$HOME/.local/bin:$PATH"

scala-cli test tests/project.scala tests shared/src backend/src --platform jvm --server=false "$@"
