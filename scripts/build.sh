#!/usr/bin/env bash
# Build frontend Scala.js menjadi satu berkas app.js yang disajikan Cask.
set -euo pipefail
cd "$(dirname "$0")/.."

export JAVA_HOME="${JAVA_HOME:-$HOME/.local/lib/jvm/current}"
export PATH="$JAVA_HOME/bin:$HOME/.local/bin:$PATH"

scala-cli --power package frontend/project.scala frontend/src shared/src \
  --js \
  --main-class palawijohub.frontend.Main \
  -o backend/src/main/resources/public/app.js \
  --server=false -f "$@"
